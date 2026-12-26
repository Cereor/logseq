(ns frontend.util.text-format
  "Pure text transforms behind the editor's selection toolbar: toggling inline
  markers, colored highlights and clearing formatting.

  A colored highlight is an ordinary highlight whose text starts with a style
  token, so other markdown tools still show it as a highlight:

    =={red}text==            red background
    =={text:blue}text==      blue text, no background
    =={red text:blue}text==  both

  A color is a palette name or a `#hex` value. Every transform returns
  {:value :start :end} with the selection on the inner text, so toolbar actions
  can be chained on the same selection."
  (:require [clojure.string :as string]
            [goog.string :as gstring]))

(def palette
  "Theme-aware colors, shared with the table editor."
  ["red" "orange" "yellow" "green" "teal" "blue" "purple" "pink" "gray"])

(def ^:private palette-set (set palette))

(defn normalize-color
  "A palette name or `#hex` color in canonical form, or nil. `:default` stands
  for the theme's plain highlight color."
  [color]
  (if (= :default color)
    :default
    (let [s (some-> color str string/trim string/lower-case)]
      (cond
        (string/blank? s) nil
        (contains? palette-set s) s
        ;; anchored: cljs re-matches accepts a shorter alternative otherwise
        (re-matches #"^#(?:[0-9a-f]{8}|[0-9a-f]{6}|[0-9a-f]{3})$" s) s
        :else nil))))

(defn parse-style
  "Parse the body of a `{...}` style token into {:bg color, :fg color}. Returns
  nil when any part is not a color, so ordinary text in braces is left alone."
  [body]
  (let [parts (remove string/blank? (string/split (str body) #"\s+"))]
    (when (seq parts)
      (reduce (fn [acc part]
                (let [[_ _ text-color] (re-matches #"(?i)(text|fg):(.+)" part)
                      kind (if text-color :fg :bg)
                      color (normalize-color (or text-color part))]
                  (if (and (string? color) (not (contains? acc kind)))
                    (assoc acc kind color)
                    (reduced nil))))
              {}
              parts))))

(def ^:private token-re #"^\{([^{}\n]*)\}")

(defn split-style-token
  "When `s` starts with a valid style token, return [style rest-of-s]."
  [s]
  (let [s (str s)]
    (when-let [[whole body] (re-find token-re s)]
      (when-let [style (parse-style body)]
        [style (subs s (count whole))]))))

(defn style->token
  "Serialize a style map. A `:default` background only survives next to a text
  color, where it has to be spelled out as yellow."
  [{:keys [bg fg]}]
  (let [bg (if (= :default bg) (when fg "yellow") bg)
        parts (cond-> []
                bg (conj bg)
                fg (conj (str "text:" fg)))]
    (when (seq parts)
      (str "{" (string/join " " parts) "}"))))

(defn style->css
  "Class names and inline style that render a parsed style."
  [{:keys [bg fg]}]
  {:class (string/join " " (cond-> ["ls-hl"]
                             (contains? palette-set bg) (conj (str "ls-hl-bg-" bg))
                             (contains? palette-set fg) (conj (str "ls-hl-fg-" fg))
                             (nil? bg) (conj "ls-hl-no-bg")))
   :style (cond-> {}
            (and (string? bg) (string/starts-with? bg "#")) (assoc :background-color bg)
            (and (string? fg) (string/starts-with? fg "#")) (assoc :color fg))})

;;; Selection helpers

(defn- clamp [n lo hi] (max lo (min n hi)))

(defn- sub
  "subs that clamps its bounds instead of throwing."
  [s a b]
  (let [n (count s)]
    (subs s (clamp a 0 n) (clamp b 0 n))))

(defn- whitespace? [ch] (some? (re-matches #"\s" (str ch))))

(defn- trim-range
  "Shrink [start end] so it starts and ends on non-whitespace. Markers next to
  spaces do not parse, so a double-clicked word with its trailing space must
  not be wrapped as is."
  [value start end]
  (let [start (clamp start 0 (count value))
        end (clamp end start (count value))
        start (loop [i start]
                (if (and (< i end) (whitespace? (.charAt value i))) (recur (inc i)) i))
        end (loop [i end]
              (if (and (> i start) (whitespace? (.charAt value (dec i)))) (recur (dec i)) i))]
    [start end]))

(defn- run-before [value i ch]
  (loop [k 0]
    (if (and (< k i) (= ch (.charAt value (- i k 1)))) (recur (inc k)) k)))

(defn- run-after [value i ch]
  (loop [k 0]
    (if (and (< (+ i k) (count value)) (= ch (.charAt value (+ i k)))) (recur (inc k)) k)))

(defn- wrapped-by?
  "Is [start end] directly surrounded by `marker`? Single `*` / `_` need an odd
  run, so the inner text of `**bold**` is not mistaken for italic."
  [value start end marker]
  (let [n (count marker)
        ch (subs marker 0 1)]
    (if (every? #(= ch %) (map str marker))
      (let [r1 (run-before value start ch)
            r2 (run-after value end ch)]
        (if (and (= n 1) (contains? #{"*" "_"} ch))
          (and (odd? r1) (odd? r2))
          (and (>= r1 n) (>= r2 n))))
      (and (= marker (sub value (- start n) start))
           (= marker (sub value end (+ end n)))))))

(defn- result [value start end]
  {:value value :start start :end end})

(defn toggle-marker
  "Wrap the selection in `marker`, or unwrap it when it already is (whether the
  markers sit just outside the selection or are part of it)."
  [value start end marker]
  (let [value (str value)
        n (count marker)
        [start end] (trim-range value start end)
        text (subs value start end)]
    (cond
      (= start end)
      (result (str (subs value 0 start) marker marker (subs value end))
              (+ start n) (+ start n))

      (wrapped-by? value start end marker)
      (result (str (subs value 0 (- start n)) text (subs value (+ end n)))
              (- start n) (- end n))

      (and (> (count text) (* 2 n))
           (string/starts-with? text marker)
           (string/ends-with? text marker)
           (wrapped-by? text n (- (count text) n) marker))
      (result (str (subs value 0 start) (subs text n (- (count text) n)) (subs value end))
              start (- end (* 2 n)))

      :else
      (result (str (subs value 0 start) marker text marker (subs value end))
              (+ start n) (+ end n)))))

;;; Colored highlights

(defn- opener-re [marker]
  (re-pattern (str (gstring/regExpEscape marker) "(\\{[^{}\\n]*\\})?$")))

(defn- token-style
  "Style of a token string like `{red}`. Unknown tokens count as an empty
  style so that recoloring replaces them instead of nesting a new highlight."
  [token]
  (or (parse-style (subs token 1 (dec (count token)))) {}))

(defn find-highlight
  "The highlight that exactly wraps [start end], either with its markers just
  outside the selection or included in it. Returns the outer and inner ranges
  and its style; a plain highlight has the style {:bg :default}."
  [value start end marker]
  (let [value (str value)
        n (count marker)
        text (subs value start end)]
    (or
     (let [[opener token] (re-find (opener-re marker) (subs value 0 start))]
       (when (and opener (= marker (sub value end (+ end n))))
         {:outer-start (- start (count opener))
          :outer-end (+ end n)
          :inner-start start
          :inner-end end
          :style (if token (token-style token) {:bg :default})}))
     (when (and (>= (count text) (* 2 n))
                (string/starts-with? text marker)
                (string/ends-with? text marker))
       (let [body (subs text n (- (count text) n))
             [style rest-text] (or (split-style-token body) [nil body])]
         {:outer-start start
          :outer-end end
          :inner-start (+ start n (- (count body) (count rest-text)))
          :inner-end (- end n)
          :style (or style {:bg :default})})))))

(defn- wrap-lines
  "Wrap every non-blank line of `text` separately: a highlight cannot span a
  line break."
  [text open close]
  (->> (string/split text #"\n" -1)
       (map (fn [line]
              (let [[_ lead body trail] (re-matches #"^(\s*)([\s\S]*?)(\s*)$" line)]
                (if (string/blank? body)
                  line
                  (str lead open body close trail)))))
       (string/join "\n")))

(defn apply-style
  "Give the selection a background (`kind` :bg) or text color (:fg). `color` is
  a palette name, `#hex`, :default (plain highlight) or nil to clear that kind.
  Applying the color a span already has toggles it off; a highlight left with
  no style at all is removed."
  [value start end marker kind color]
  (let [value (str value)
        [start end] (trim-range value start end)
        color (normalize-color color)
        found (when (< start end) (find-highlight value start end marker))]
    (cond
      found
      (let [{:keys [outer-start outer-end inner-start inner-end style]} found
            inner (subs value inner-start inner-end)
            style' (if (or (nil? color) (= color (get style kind)))
                     (dissoc style kind)
                     (assoc style kind color))
            before (subs value 0 outer-start)
            after (subs value outer-end)]
        (if (empty? style')
          (result (str before inner after)
                  outer-start (+ outer-start (count inner)))
          (let [opener (str marker (when-not (= style' {:bg :default})
                                     (style->token style')))]
            (result (str before opener inner marker after)
                    (+ outer-start (count opener))
                    (+ outer-start (count opener) (count inner))))))

      (or (nil? color) (= start end))
      (result value start end)

      :else
      (let [text (subs value start end)
            opener (str marker (style->token {kind color}))
            multi-line? (string/includes? text "\n")
            wrapped (if multi-line?
                      (wrap-lines text opener marker)
                      (str opener text marker))]
        (if multi-line?
          (result (str (subs value 0 start) wrapped (subs value end))
                  start (+ start (count wrapped)))
          (result (str (subs value 0 start) wrapped (subs value end))
                  (+ start (count opener))
                  (+ start (count opener) (count text))))))))

;;; Clearing

(def ^:private wrap-markers ["**" "__" "~~" "==" "^^" "`" "*" "_"])

(defn- expand-over-markers
  "Grow [start end] outward over every marker or highlight wrapping it."
  [value start end]
  (loop [start start end end guard 0]
    (let [hl (or (find-highlight value start end "==")
                 (find-highlight value start end "^^"))
          hl (when (and hl (or (< (:outer-start hl) start) (> (:outer-end hl) end))) hl)
          marker (when-not hl
                   (some #(when (wrapped-by? value start end %) %) wrap-markers))]
      (cond
        (> guard 10) [start end]
        hl (recur (:outer-start hl) (:outer-end hl) (inc guard))
        marker (recur (- start (count marker)) (+ end (count marker)) (inc guard))
        :else [start end]))))

(defn strip-markup
  "Remove inline emphasis markup from `text`, keeping links and refs."
  [text]
  (-> (str text)
      (string/replace #"(==|\^\^)\{[^{}\n]*\}" "$1")
      (string/replace #"\*\*|__|~~|==|\^\^|`" "")
      (string/replace #"\*" "")
      ;; no lookbehind: the Android build targets ES6
      (string/replace #"(^|[^A-Za-z0-9_])_+" "$1")
      (string/replace #"_+(?![A-Za-z0-9])" "")))

(defn clear-formatting
  "Strip emphasis from the selection, including markers that wrap it."
  [value start end]
  (let [value (str value)
        [start end] (trim-range value start end)]
    (if (= start end)
      (result value start end)
      (let [[start end] (expand-over-markers value start end)
            text (strip-markup (subs value start end))]
        (result (str (subs value 0 start) text (subs value end))
                start (+ start (count text)))))))
