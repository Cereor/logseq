(ns frontend.util.notes
  "Pure helpers for quick notes: titles, blocks, previews and tile layout."
  (:require [clojure.string :as string]))

(def max-title-length 60)

(defn clean-title
  "Make a line usable as a page name (it also becomes a file name)."
  [s]
  (-> (or s "")
      (string/replace #"\[\[|\]\]" "")
      (string/replace #"^[#\-*>\s]+" "")
      ;; a slash would turn the note into a namespace
      (string/replace #"\s*/+\s*" "-")
      (string/replace #"\s+" " ")
      (string/replace #"^[\s\-.]+|[\s\-.]+$" "")))

(defn- shorten [s]
  (if (<= (count s) max-title-length)
    s
    (let [cut (subs s 0 max-title-length)
          space (string/last-index-of cut " ")]
      (str (string/trimr (if (and space (> space 20)) (subs cut 0 space) cut)) "…"))))

(defn- body-lines [body]
  (->> (string/split-lines (or body ""))
       (map string/trimr)
       (remove string/blank?)
       (mapv #(string/replace % #"^\s*[-*]\s+" ""))))

(defn parse-draft
  "Turn what was typed into {:title :blocks}, or nil when there is nothing to
  save. Without a title the first line becomes one; it only stays in the body
  when the title could not hold all of it."
  [{:keys [title body]} fallback-title]
  (let [lines (body-lines body)
        title' (clean-title title)]
    (cond
      (not (string/blank? title'))
      {:title (shorten title')
       :blocks (cond->> lines
                 (not= title' (shorten title')) (into [(string/trim title)]))}

      (seq lines)
      (let [candidate (clean-title (first lines))
            short (shorten candidate)]
        (if (string/blank? candidate)
          {:title fallback-title :blocks lines}
          {:title short
           :blocks (if (= candidate (string/trim (first lines)) short)
                     (vec (rest lines))
                     lines)})))))

(defn unique-title
  "Append (2), (3)... until `taken?` says the title is free."
  [title taken?]
  (if-not (taken? title)
    title
    (first (remove taken? (map #(str title " (" % ")") (iterate inc 2))))))

(defn plain-text
  "Strip the markup that would be noise in a tile's preview. The Android build
  targets ES6, so these patterns can't use the `s` flag or lookbehind."
  [content]
  (-> (or content "")
      (string/replace #"```[\s\S]*?(```|$)" "")
      (string/replace #"#\+BEGIN_\w+[\s\S]*?(#\+END_\w+|$)" "")
      (string/replace #"(?m)^\s*[\w.-]+::.*$" "")
      (string/replace #"(?m)^\s*(SCHEDULED|DEADLINE):.*$" "")
      (string/replace #"\{\{[^}]*\}\}" "")
      (string/replace #"!\[([^\]]*)\]\([^)]*\)(\{[^}]*\})?" "🖼 $1")
      (string/replace #"\[([^\]]+)\]\([^)]*\)" "$1")
      (string/replace #"#?\[\[([^\]]*)\]\]" "$1")
      (string/replace #"\(\([0-9a-f-]{36}\)\)" "")
      (string/replace #"(==|\^\^)(\{[^}]*\})?" "")
      (string/replace #"\*\*|__|~~|`" "")
      (string/replace #"(?m)^\s*#+\s+" "")
      (string/replace #"(?m)^(TODO|DOING|NOW|LATER|WAITING|IN-PROGRESS)\s+" "☐ ")
      (string/replace #"(?m)^DONE\s+" "☑ ")
      (string/replace #"(?m)^CANCELL?ED\s+" "✕ ")
      (string/replace #"\n\s*\n+" "\n")
      string/trim))

(defn preview
  "The first few lines of a note as plain text."
  [contents max-lines]
  (->> contents
       (map plain-text)
       (remove string/blank?)
       (mapcat string/split-lines)
       (take max-lines)
       (string/join "\n")))

(defn columns
  "Deal items into `n` columns row by row, so the newest stay at the top."
  [n items]
  (let [items (vec items)]
    (mapv (fn [i] (vec (take-nth n (drop i items)))) (range n))))

(defn sort-notes [notes]
  (sort-by (juxt (comp not :pinned?) (comp - :time) :title) notes))
