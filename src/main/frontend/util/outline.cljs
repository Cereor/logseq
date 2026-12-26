(ns frontend.util.outline
  "Pure heading outline (table of contents) for a page.

  Logseq pages are written two ways and the outline has to make sense of both:
  nested blocks (a `## Scene` block inside a `# Act` block) and flat markdown (a
  `# Act` block followed by a sibling `## Scene` block). A heading is nested under
  the closest earlier heading that either contains it in the block tree or, at the
  same block depth, has a smaller heading rank. Text blocks belong to the heading
  whose section they fall in, which gives each section a word count."
  (:require [clojure.string :as string]))

(def words-per-minute
  "Typical narration pace, used for the read-aloud estimate."
  150)

(defn heading-rank
  "Rank 1-6 of a block's `:heading` property, or nil when it is not a heading.
  `heading:: true` gets its rank from the block depth, the same way the block
  renderer picks its h-tag."
  [heading depth]
  (cond
    (true? heading) (min (inc (or depth 1)) 6)
    (number? heading) (max 1 (min (int heading) 6))
    :else nil))

(defn bold-heading?
  "Is this block one bold line, optionally followed by tags? Many people title
  their sections like that; the caller takes it for a heading at the top level or
  when something is below it."
  [content]
  (boolean
   (re-matches #"\s*\*\*[^*\n]+\*\*:?(\s+#(\[\[[^\]\n]+\]\]|[^\s#]+))*\s*"
               (first (string/split-lines (str content " "))))))

(def ^:private property-line-re #"^\s*[^\s:]+::(\s|$)")

(defn- property-line? [line]
  (boolean (re-find property-line-re line)))

(def ^:private planning-line-re #"^\s*(SCHEDULED|DEADLINE):\s")

(defn- body-lines
  "Lines of a block's content without its property and planning lines."
  [content]
  (->> (string/split-lines (str content))
       (remove property-line?)
       (remove #(re-find planning-line-re %))))

(defn strip-inline
  "Plain text of one line of inline markdown."
  [s]
  (-> (str s)
      (string/replace #"(==|\^\^)\{[^{}\n]*\}" "$1")
      (string/replace #"!?\[([^\]]*)\]\([^)]*\)" "$1")
      (string/replace #"#?\[\[([^\]]*)\]\]" "$1")
      (string/replace #"\(\([0-9a-f-]{36}\)\)" "")
      (string/replace #"\*\*|__|~~|==|\^\^|`|\*" "")
      (string/replace #"\s+" " ")
      (string/trim)))

(defn heading-title
  "Display title of a heading block: its first line without the `#` prefix, task
  marker, priority or inline markup."
  [content]
  (let [line (or (first (remove string/blank? (body-lines content))) "")]
    (-> line
        (string/replace #"^\s*#{1,6}\s+" "")
        (string/replace #"^(TODO|DOING|DONE|LATER|NOW|WAIT|WAITING|CANCELED|CANCELLED|IN-PROGRESS)\s+" "")
        (string/replace #"\[#[ABC]\]\s*" "")
        (strip-inline))))

(def ^:private word-char-re (js/RegExp. "[\\p{L}\\p{N}]" "u"))

(defn count-words
  "Words in a block's text, skipping its properties. Unicode aware, so Cyrillic
  and other scripts count the same as Latin."
  [content]
  (->> (body-lines content)
       (mapcat #(string/split (strip-inline %) #"\s+"))
       (filter #(.test word-char-re %))
       (count)))

(defn speaking-time
  "Rough read-aloud duration of `words` as M:SS."
  [words]
  (let [seconds (js/Math.round (* 60 (/ (or words 0) words-per-minute)))]
    (str (quot seconds 60) ":" (.padStart (str (rem seconds 60)) 2 "0"))))

(defn- pop?
  "Should the open heading `top` be closed before `node` (with heading rank
  `rank`, nil for text) is placed?"
  [top node rank]
  (and (not (contains? (:ancestor-ids node) (:id top)))
       (or (> (:depth top) (:depth node))
           (and (= (:depth top) (:depth node))
                (or (:has-children? top)
                    (and (some? rank) (>= (:rank top) rank)))))))

(defn- with-totals
  "Add each entry's :total-words, its own words plus all of its sub-sections."
  [entries]
  (let [entries (vec entries)
        n (count entries)]
    (mapv (fn [i]
            (let [{:keys [level words]} (nth entries i)
                  sub (->> (range (inc i) n)
                           (map #(nth entries %))
                           (take-while #(> (:level %) level))
                           (map :words)
                           (reduce + 0))]
              (assoc (nth entries i) :total-words (+ words sub))))
          (range n))))

(defn build
  "Build the outline from page blocks in document order. Each node is a map of
  :id, :uuid, :depth (1 = top level), :ancestor-ids (set of block ids above it),
  :has-children?, :heading (the `:heading` property) and :content.

  Returns {:entries [...] :total-words n}. An entry has :id, :uuid, :title,
  :rank, :level (0 = top of the outline), :words (its own section) and
  :total-words (including sub-sections)."
  [nodes]
  (loop [nodes (seq nodes)
         stack []
         entries []
         total 0]
    (if-let [node (first nodes)]
      (let [rank (heading-rank (:heading node) (:depth node))
            stack (loop [s stack]
                    (if (and (seq s) (pop? (peek s) node rank))
                      (recur (pop s))
                      s))
            words (count-words (:content node))
            total (+ total words)]
        (if rank
          (recur (next nodes)
                 (conj stack {:i (count entries)
                              :id (:id node)
                              :depth (:depth node)
                              :rank rank
                              :has-children? (:has-children? node)})
                 (conj entries {:id (:id node)
                                :uuid (:uuid node)
                                :title (heading-title (:content node))
                                :rank rank
                                :level (count stack)
                                :words words})
                 total)
          (recur (next nodes)
                 stack
                 (if-let [owner (peek stack)]
                   (update-in entries [(:i owner) :words] + words)
                   entries)
                 total)))
      {:entries (with-totals entries)
       :total-words total})))

(defn visible-entries
  "Entries not hidden under a collapsed entry. `collapsed` is a set of ids."
  [entries collapsed]
  (loop [entries entries
         hide-below nil
         result []]
    (if-let [entry (first entries)]
      (if (and hide-below (> (:level entry) hide-below))
        (recur (rest entries) hide-below result)
        (recur (rest entries)
               (when (contains? collapsed (:id entry)) (:level entry))
               (conj result entry)))
      result)))

(defn neighbour
  "The uuid one step from `current` in `uuids`, or nil at the end. With no
  current one, forward starts at the first."
  [uuids current step]
  (let [uuids (vec uuids)
        i (.indexOf uuids current)]
    (cond
      (neg? i) (when (pos? step) (first uuids))
      :else (get uuids (+ i step)))))

(defn has-children?
  "Does the entry at `i` have sub-entries?"
  [entries i]
  (let [entry (nth entries i nil)
        next-entry (nth entries (inc i) nil)]
    (boolean (and entry next-entry (> (:level next-entry) (:level entry))))))
