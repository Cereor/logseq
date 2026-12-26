(ns frontend.util.tasks
  "Pure rules that sort task blocks into the sections of the Tasks page.

  The aim is to keep real commitments apart from the lines a journal template
  stamps into every day: a routine only matters on its own day, while a real
  task that was missed asks for a decision (do it, postpone it, or let it go)."
  (:require [clojure.string :as string]))

(def open-markers #{"TODO" "DOING" "NOW" "LATER" "WAITING" "WAIT" "IN-PROGRESS"})
(def doing-markers #{"DOING" "NOW" "IN-PROGRESS"})
(def canceled-markers #{"CANCELED" "CANCELLED"})

(def missed-days
  "How long a missed task keeps asking for a decision before it moves to Old."
  14)

(def routine-min-days
  "A text seen on this many journal days counts as routine even when no
  template holds it any more."
  5)

;;; Days are yyyymmdd ints, like :block/journal-day

(def ^:private ms-per-day 86400000)

(defn- day->utc [day]
  (js/Date.UTC (quot day 10000) (dec (rem (quot day 100) 100)) (rem day 100)))

(defn- utc->day [ms]
  (let [d (js/Date. ms)]
    (+ (* 10000 (.getUTCFullYear d)) (* 100 (inc (.getUTCMonth d))) (.getUTCDate d))))

(defn add-days [day n]
  (utc->day (+ (day->utc day) (* n ms-per-day))))

(defn days-between
  "Days from `a` to `b`; negative when `b` is earlier."
  [a b]
  (js/Math.round (/ (- (day->utc b) (day->utc a)) ms-per-day)))

(defn weekday
  "0 is Monday."
  [day]
  (mod (+ 6 (.getUTCDay (js/Date. (day->utc day)))) 7))

(defn next-monday [day]
  (add-days day (- 7 (weekday day))))

(defn js-date->day [^js d]
  (+ (* 10000 (.getFullYear d)) (* 100 (inc (.getMonth d))) (.getDate d)))

(defn day->js-date [day]
  (js/Date. (quot day 10000) (dec (rem (quot day 100) 100)) (rem day 100)))

(defn day->iso [day]
  (let [s (str day)]
    (str (subs s 0 4) "-" (subs s 4 6) "-" (subs s 6 8))))

(defn iso->day [s]
  (when-let [[_ y m d] (re-matches #"(\d{4})-(\d{2})-(\d{2})" (str s))]
    (let [day (js/parseInt (str y m d) 10)]
      ;; reject dates that roll over, like 2026-02-31
      (when (= day (utc->day (day->utc day))) day))))

(defn week-page-range
  "[monday sunday] for a weekly plan page named like 2026-W52 (ISO weeks)."
  [page-name]
  (when-let [[_ y w] (re-matches #"(?i)(\d{4})-w(\d{1,2})" (str page-name))]
    (let [year (js/parseInt y 10)
          week (js/parseInt w 10)]
      (when (<= 1 week 53)
        (let [jan-4 (+ (* 10000 year) 104)
              monday (add-days jan-4 (+ (- (weekday jan-4)) (* 7 (dec week))))]
          [monday (add-days monday 6)])))))

;;; Titles

(def ^:private marker-re
  #"^(?:#+\s+)?(?:TODO|DOING|DONE|NOW|LATER|WAITING|WAIT|CANCELED|CANCELLED|IN-PROGRESS)(?:\s+|$)")

(defn title
  "The task's first line without its marker and priority."
  [content]
  (-> (or (first (string/split-lines (or content ""))) "")
      string/trim
      (string/replace-first marker-re "")
      (string/replace-first #"^\[#[A-Ca-c]\]\s*" "")
      string/trim))

(defn placeholder?
  "Template lines nobody filled in: an empty task or a bare [hint]."
  [title]
  (or (string/blank? title)
      (some? (re-matches #"\[[^\[\]]*\]" title))))

(defn- title-key [title]
  (string/lower-case (string/trim title)))

(defn routine-titles
  "Titles that are routine: they appear in a template, or repeat across journals."
  [tasks template-titles]
  (->> tasks
       (filter :journal-day)
       (group-by (comp title-key :title))
       (keep (fn [[k ts]]
               (when (>= (count (distinct (map :journal-day ts))) routine-min-days) k)))
       (into (set (map title-key template-titles)))))

;;; Outcomes

(def failed-tag "#FAILED")

(defn- tagged-outcome
  "What a task's own tag says about it. Planners often close a line by tagging it
  and leave the marker alone."
  [title]
  (when-let [[_ tag] (re-find #"(?i)(?:^|\s)#(failed|postpound|postponed|cancell?ed)(?![\w-])" (str title))]
    (if (= "failed" (string/lower-case tag)) :failed :dropped)))

(defn status
  ":open, :doing, :done, :failed or :dropped."
  [{:keys [marker title failed-day]}]
  (cond
    (= "DONE" marker) :done
    (or failed-day (= :failed (tagged-outcome title))) :failed
    (or (contains? canceled-markers marker) (tagged-outcome title)) :dropped
    (contains? doing-markers marker) :doing
    :else :open))

(defn strip-failed-tag [content]
  (string/replace content #"(?i)[ \t]*#failed(?![\w-])" ""))

(defn own-day
  "The day a task was given, by date or by the journal it is in."
  [{:keys [scheduled deadline journal-day]}]
  (or scheduled deadline journal-day))

(defn routine?
  [{:keys [title scheduled deadline journal-day]} routines]
  (boolean (and journal-day
                (not (or scheduled deadline))
                (contains? routines (title-key title)))))

;;; Sections

(defn- due-day [{:keys [page-name] :as task}]
  (or (own-day task) (second (week-page-range page-name))))

(defn section
  "Which section an open task belongs to on `today`, or nil to hide it."
  [{:keys [title marker scheduled deadline journal-day page-name repeated?] :as task} routines today]
  (let [day (due-day task)
        planned? (or scheduled deadline)
        late (if day (days-between day today) 0)
        doing? (contains? doing-markers marker)
        [week-start] (when-not (or planned? journal-day) (week-page-range page-name))]
    (cond
      (placeholder? title) nil
      (routine? task routines) (when (= day today) (if doing? :now :routine))
      (and doing? (<= late missed-days)) :now
      (nil? day) :someday
      (and repeated? (pos? late)) :today
      (> late missed-days) :old
      (pos? late) :missed
      week-start (if (<= week-start today) :week :upcoming)
      (zero? late) :today
      :else :upcoming)))

(defn- order-key [{:keys [priority day title]}]
  [(or priority "D") (or day 99999999) title])

(defn board
  "Open tasks grouped by section. Each task is a map of :title :marker :priority
  :scheduled :deadline :journal-day :page-name :repeated?."
  [tasks {:keys [today template-titles]}]
  (let [routines (routine-titles tasks template-titles)
        groups (->> tasks
                    (filter #(and (contains? open-markers (:marker %))
                                  (contains? #{:open :doing} (status %))))
                    (keep (fn [task]
                            (when-let [s (section task routines today)]
                              (let [day (due-day task)]
                                (assoc task :section s :day day)))))
                    (group-by :section))
        by-priority #(vec (sort-by order-key %))
        by-day #(vec (sort-by (juxt :day order-key) %))
        newest-first #(vec (sort-by (juxt (comp - :day) order-key) %))]
    (cond-> (update-vals groups by-priority)
      (:upcoming groups) (assoc :upcoming (by-day (:upcoming groups)))
      ;; journal order, the template's order means something
      (:routine groups) (assoc :routine (vec (:routine groups)))
      (:missed groups) (assoc :missed (newest-first (:missed groups)))
      (:old groups) (assoc :old (newest-first (:old groups))))))

(defn failed
  "Tasks marked as failed in the last `missed-days` days, newest first."
  [tasks today]
  (->> tasks
       (filter #(= :failed (status %)))
       (map #(update % :failed-day (fn [day] (or day (due-day %)))))
       (filter :failed-day)
       (filter #(<= 0 (days-between (:failed-day %) today) missed-days))
       (sort-by (comp - :failed-day))
       vec))

(defn progress
  "[done total] of today's own journal lines, placeholders left out."
  [tasks today]
  (let [ts (->> tasks
                (filter #(= today (or (:scheduled %) (:journal-day %))))
                (remove #(placeholder? (:title %)))
                (remove #(contains? #{:failed :dropped} (status %))))]
    [(count (filter #(= :done (status %)) ts)) (count ts)]))
