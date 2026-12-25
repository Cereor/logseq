(ns frontend.util.table
  "Parsing, editing and serializing GFM-style markdown tables that live inside
  block content, plus the per-column styling stored alongside them.

  A table is represented as

      {:header [\"Name\" \"Age\"]
       :aligns [nil :center]
       :rows   [[\"Ann\" \"30\"]]}

  where every cell is the raw markdown source of that cell. Alignment lives in
  the markdown itself (the `:---:` delimiter row); colors and text styling have
  no markdown equivalent and are kept in the `logseq.table.style` property, see
  `decode-style`."
  (:require [cljs.reader :as reader]
            [clojure.string :as string]))

;; ---------------------------------------------------------------------------
;; Parsing

(defn table-line?
  [line]
  (string/starts-with? (string/triml (or line "")) "|"))

(defn- strip-outer-pipes
  [line]
  (let [s (string/trim line)
        s (cond-> s (string/starts-with? s "|") (subs 1))]
    (if (and (string/ends-with? s "|")
             (not (string/ends-with? s "\\|")))
      (subs s 0 (dec (count s)))
      s)))

(defn split-cells
  "Split a table row on its unescaped pipes. `\\|` stays part of the cell."
  [line]
  (let [s (strip-outer-pipes line)
        n (count s)]
    (loop [i 0 cur "" acc []]
      (if (>= i n)
        (conj acc (string/trim cur))
        (let [c (nth s i)]
          (cond
            (and (= c \\) (< (inc i) n) (= (nth s (inc i)) \|))
            (recur (+ i 2) (str cur "\\|") acc)

            (= c \|)
            (recur (inc i) "" (conj acc (string/trim cur)))

            :else
            (recur (inc i) (str cur c) acc)))))))

(defn- delimiter-cell?
  [cell]
  (some? (re-matches #":?-+:?" (string/trim cell))))

(defn delimiter-row?
  "The `|---|:---:|` row that separates a markdown table's header from its body."
  [line]
  (and (table-line? line)
       (let [cells (split-cells line)]
         (and (seq cells) (every? delimiter-cell? cells)))))

(defn- parse-align
  [cell]
  (let [c (string/trim cell)
        left? (string/starts-with? c ":")
        right? (string/ends-with? c ":")]
    (cond
      (and left? right?) :center
      right? :right
      left? :left
      :else nil)))

(defn table-regions
  "Inclusive-exclusive line ranges of every markdown table in `content`, in order.
  Lines inside fenced code blocks are ignored."
  [content]
  (let [lines (string/split-lines (or content ""))
        n (count lines)]
    (loop [i 0 in-fence? false acc []]
      (if (>= i n)
        acc
        (let [line (nth lines i)
              fence? (string/starts-with? (string/triml line) "```")]
          (cond
            fence?
            (recur (inc i) (not in-fence?) acc)

            in-fence?
            (recur (inc i) in-fence? acc)

            (and (table-line? line)
                 (< (inc i) n)
                 (delimiter-row? (nth lines (inc i))))
            (let [end (loop [j (+ i 2)]
                        (if (and (< j n) (table-line? (nth lines j)))
                          (recur (inc j))
                          j))]
              (recur end in-fence? (conj acc {:start i :end end})))

            :else
            (recur (inc i) in-fence? acc)))))))

(defn parse-lines
  "Parse the lines of a single markdown table. Ragged rows are padded so that
  every row has the same number of cells."
  [lines]
  (let [header (split-cells (first lines))
        aligns (mapv parse-align (split-cells (second lines)))
        rows (mapv split-cells (drop 2 lines))
        width (apply max (count header) (count aligns) (map count rows))
        pad (fn [row] (into row (repeat (- width (count row)) "")))]
    {:header (pad header)
     :aligns (into (vec (take width aligns)) (repeat (- width (count aligns)) nil))
     :rows (mapv pad rows)}))

(defn get-table
  "The `idx`th markdown table in `content`, or nil. Returns the parsed table plus
  the line range it occupies."
  [content idx]
  (when-let [region (nth (table-regions content) idx nil)]
    (let [lines (subvec (vec (string/split-lines content)) (:start region) (:end region))]
      (assoc (parse-lines lines) :region region))))

;; ---------------------------------------------------------------------------
;; Serializing

(defn- pad-right
  [s width]
  (str s (apply str (repeat (max 0 (- width (count s))) " "))))

(defn- delimiter-cell
  [align width]
  (case align
    :left (str ":" (apply str (repeat (dec width) "-")))
    :right (str (apply str (repeat (dec width) "-")) ":")
    :center (str ":" (apply str (repeat (- width 2) "-")) ":")
    (apply str (repeat width "-"))))

(defn serialize
  "Render a table back to markdown, padding cells so the source stays readable."
  [{:keys [header aligns rows]}]
  (let [cols (count header)
        widths (mapv (fn [i]
                       (apply max 3 (map #(count (nth % i "")) (cons header rows))))
                     (range cols))
        fmt (fn [row]
              (str "| "
                   (->> (range cols)
                        (map (fn [i] (pad-right (nth row i "") (nth widths i))))
                        (string/join " | "))
                   " |"))
        delimiter (str "| "
                       (->> (range cols)
                            (map (fn [i] (delimiter-cell (nth aligns i nil) (nth widths i))))
                            (string/join " | "))
                       " |")]
    (string/join "\n" (concat [(fmt header) delimiter] (map fmt rows)))))

(defn replace-table
  "Swap the `idx`th markdown table in `content` for `table`."
  [content idx table]
  (if-let [region (nth (table-regions content) idx nil)]
    (let [lines (vec (string/split-lines content))]
      (string/join "\n" (concat (subvec lines 0 (:start region))
                                (string/split-lines (serialize table))
                                (subvec lines (:end region)))))
    content))

;; ---------------------------------------------------------------------------
;; Structural edits

(defn- insert-at
  [v idx x]
  (let [idx (max 0 (min idx (count v)))]
    (vec (concat (subvec v 0 idx) [x] (subvec v idx)))))

(defn- remove-at
  [v idx]
  (if (and (>= idx 0) (< idx (count v)))
    (vec (concat (subvec v 0 idx) (subvec v (inc idx))))
    v))

(defn- move-item
  [v from to]
  (if (and (< -1 from (count v)) (< -1 to (count v)) (not= from to))
    (insert-at (remove-at v from) to (nth v from))
    v))

(defn empty-row
  [table]
  (vec (repeat (count (:header table)) "")))

(defn insert-row
  [table at]
  (update table :rows insert-at at (empty-row table)))

(defn delete-row
  [table at]
  (update table :rows remove-at at))

(defn move-row
  [table from to]
  (update table :rows move-item from to))

(defn insert-col
  [table at]
  (-> table
      (update :header insert-at at "")
      (update :aligns insert-at at nil)
      (update :rows #(mapv (fn [row] (insert-at row at "")) %))))

(defn delete-col
  [table at]
  (-> table
      (update :header remove-at at)
      (update :aligns remove-at at)
      (update :rows #(mapv (fn [row] (remove-at row at)) %))))

(defn move-col
  [table from to]
  (-> table
      (update :header move-item from to)
      (update :aligns move-item from to)
      (update :rows #(mapv (fn [row] (move-item row from to)) %))))

(defn set-cell
  "Set one cell. `row` is `:header` or a zero-based index into `:rows`. Newlines
  are folded away — a markdown table row has to stay on one line."
  [table row col value]
  (let [value (-> (str value)
                  (string/replace #"\r?\n" " ")
                  ;; unescape first so re-editing an already-escaped cell is idempotent
                  (string/replace "\\|" "|")
                  (string/replace "|" "\\|")
                  string/trim)]
    (if (= row :header)
      (assoc-in table [:header col] value)
      (assoc-in table [:rows row col] value))))

(defn set-align
  [table col align]
  (assoc-in table [:aligns col] align))

;; ---------------------------------------------------------------------------
;; Styling
;;
;; Stored as EDN in the `logseq.table.style` block property, keyed by the index
;; of the table within the block:
;;
;;   logseq.table.style:: {0 {:cols {1 {:bg "blue" :bold true}} :header {:bg "gray"} :zebra true}}
;;
;; Colors are palette names, or bare hex without the leading `#` so the value
;; never looks like a tag to the markdown parser.

(def property-key :logseq.table.style)

(def palette
  "Theme-aware column colors. Each maps to `--ls-table-color-<name>` variables."
  ["red" "orange" "yellow" "green" "teal" "blue" "purple" "pink" "gray"])

(defn- hex?
  [s]
  (some? (re-matches #"(?:[0-9a-fA-F]{3}){1,2}" (str s))))

(defn color->css
  "Resolve a stored color to something CSS can use, or nil."
  [color kind]
  (when-not (string/blank? (str color))
    (cond
      (hex? color) (str "#" color)
      (some #{color} palette) (str "var(--ls-table-color-" color "-" (name kind) ")")
      :else nil)))

(defn decode-style
  "Read the style map for table `idx` out of a raw property value."
  [raw idx]
  (when-not (string/blank? (str raw))
    (try
      (let [parsed (reader/read-string (str raw))]
        (when (map? parsed)
          (let [style (get parsed idx)]
            (when (map? style) style))))
      (catch :default _e
        nil))))

(defn- prune
  "Drop nils, falses and the empty maps they leave behind, so turning every option
  back off stops the table from carrying a style at all."
  [m]
  (into {} (keep (fn [[k v]]
                   (let [v (if (map? v) (prune v) v)]
                     (when-not (or (nil? v) (false? v) (and (coll? v) (empty? v)))
                       [k v])))
                 m)))

(defn encode-style
  "Merge `style` in as table `idx` and render the whole property value back to EDN.
  Returns nil when nothing is styled any more, so the property can be dropped."
  [raw idx style]
  (let [all (try
              (let [parsed (reader/read-string (str (or raw "{}")))]
                (if (map? parsed) parsed {}))
              (catch :default _e {}))
        style (prune style)
        all (if (empty? style) (dissoc all idx) (assoc all idx style))]
    (when (seq all)
      (pr-str all))))

(defn- shift-col-styles
  [style f]
  (let [cols (:cols style)]
    (if (seq cols)
      (assoc style :cols (into {} (keep (fn [[k v]]
                                          (when-let [k' (f k)]
                                            [k' v]))
                                        cols)))
      style)))

(defn style-insert-col
  [style at]
  (shift-col-styles style (fn [k] (if (>= k at) (inc k) k))))

(defn style-delete-col
  [style at]
  (shift-col-styles style (fn [k] (cond (= k at) nil (> k at) (dec k) :else k))))

(defn style-move-col
  [style from to]
  (shift-col-styles style
                    (fn [k]
                      (cond
                        (= k from) to
                        (and (< from k) (<= k to)) (dec k)
                        (and (<= to k) (< k from)) (inc k)
                        :else k))))
