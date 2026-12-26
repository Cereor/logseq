(ns frontend.util.planner
  "Pure calendar rules for the planner: weeks, months and quarters, and the names
  of their plan pages. Days are yyyymmdd ints; weeks are ISO weeks."
  (:require [clojure.string :as string]
            [frontend.util.tasks :as tasks]))

(def views [:week :month :quarter])

(defn- pad [n]
  (if (< n 10) (str "0" n) (str n)))

(defn- year-of [day] (quot day 10000))
(defn- month-of [day] (rem (quot day 100) 100))
(defn- quarter-of [day] (inc (quot (dec (month-of day)) 3)))

(defn month-start [day]
  (inc (* 100 (quot day 100))))

(defn add-months
  "First day of the month `n` months away."
  [day n]
  (let [months (+ (* 12 (year-of day)) (dec (month-of day)) n)]
    (+ (* 10000 (quot months 12)) (* 100 (inc (rem months 12))) 1)))

(defn week-start [day]
  (tasks/add-days day (- (tasks/weekday day))))

(defn week-days [day]
  (mapv #(tasks/add-days (week-start day) %) (range 7)))

(defn iso-week
  "[year week]. A week belongs to the year its Thursday is in."
  [day]
  (let [thursday (tasks/add-days (week-start day) 3)
        year (year-of thursday)]
    [year (inc (quot (tasks/days-between (+ (* 10000 year) 101) thursday) 7))]))

(defn period
  "The week, month or quarter around `day`, and the page that holds its plan.
  The names match those of the weekly journal plugin, so existing plans are used."
  [view day]
  (case view
    :week (let [[year week] (iso-week day)
                start (week-start day)]
            {:view view :number week :start start :end (tasks/add-days start 6)
             :page (str year "-W" (pad week))})
    :month (let [start (month-start day)]
             {:view view :start start :end (tasks/add-days (add-months start 1) -1)
              :page (str (year-of day) "-" (pad (month-of day)))})
    :quarter (let [q (quarter-of day)
                   start (+ (* 10000 (year-of day)) (* 100 (inc (* 3 (dec q)))) 1)]
               {:view view :number q :start start :end (tasks/add-days (add-months start 3) -1)
                :page (str (year-of day) "/Q" q)})))

(defn shift
  "First day of the period `n` periods away."
  [view day n]
  (let [{:keys [start]} (period view day)]
    (case view
      :week (tasks/add-days start (* 7 n))
      :month (add-months start n)
      :quarter (add-months start (* 3 n)))))

(defn month-grid
  "The weeks that cover a month, seven days each."
  [day]
  (let [{:keys [start end]} (period :month day)]
    (->> (iterate #(tasks/add-days % 7) (week-start start))
         (take-while #(<= % end))
         (mapv week-days))))

(defn quarter-months [day]
  (let [{:keys [start]} (period :quarter day)]
    (mapv #(add-months start %) (range 3))))

(defn in-month? [day month-day]
  (= (quot day 100) (quot month-day 100)))

(defn period-page?
  "Is this the name of a plan page: a week, month, quarter or year? Also knows
  spelled out names like \"Week 05 2026\" and \"Mar 2026\"."
  [page-name]
  (let [page-name (str page-name)]
    (boolean
     (or (re-matches #"(?i)\d{4}([-/](q[1-4]|w\d{1,2}|\d{2}))?([-/]w\d{1,2})?" page-name)
         (re-matches #"(?i)(week \d{1,2}|jan(uary)?|feb(ruary)?|mar(ch)?|apr(il)?|may|june?|july?|aug(ust)?|sept?(ember)?|oct(ober)?|nov(ember)?|dec(ember)?)[ -]\d{4}" page-name)))))

(defn goal-status
  "Like `tasks/status`, for plan lines that are often written without a marker."
  [{:keys [marker title] :as goal}]
  (let [status (tasks/status goal)]
    (if (and (= :open status) (nil? marker) (re-find #"(?i)#success(?![\w-])" (str title)))
      :done
      status)))

;;; Tasks by day

(def ^:private status-order {:doing 0 :open 1 :done 2 :failed 3 :dropped 4})

(defn days
  "{day {:tasks [...] :routine [done total]}}. Lines that templates stamp into
  every day are only counted, so the real plans stay visible."
  [{:keys [tasks template-titles]}]
  (let [routines (tasks/routine-titles tasks template-titles)]
    (->> tasks
         (remove #(tasks/placeholder? (:title %)))
         (keep (fn [task]
                 (when-let [day (tasks/own-day task)]
                   (assoc task
                          :day day
                          :status (tasks/status task)
                          :routine? (tasks/routine? task routines)))))
         (group-by :day)
         (reduce-kv (fn [m day ts]
                      (let [{routine true own false} (group-by (comp boolean :routine?) ts)]
                        (assoc m day
                               {:tasks (vec (sort-by (juxt (comp status-order :status)
                                                           #(or (:priority %) "D"))
                                                     own))
                                :routine [(count (filter #(= :done (:status %)) routine))
                                          (count routine)]})))
                    {}))))

(defn totals
  "How many of a period's own tasks are open, done and failed."
  [days {:keys [start end]}]
  (->> days
       (filter (fn [[day _]] (<= start day end)))
       (mapcat (comp :tasks val))
       (map #(if (= :doing (:status %)) :open (:status %)))
       frequencies))

(defn leftovers
  "Open goals written on a plan page that were never given a day."
  [tasks page]
  (->> tasks
       (filter #(= (string/lower-case page) (string/lower-case (str (:page-name %)))))
       (remove #(or (tasks/own-day %) (tasks/placeholder? (:title %))))
       (filter #(contains? #{:open :doing} (tasks/status %)))
       (mapv #(assoc % :status (tasks/status %)))))

;;; Templates

(def ^:private template-patterns
  {:week #"(?i)week(ly)?\s+plan|план.*тиж|тижнев.*план"
   :month #"(?i)month(ly)?\s+plan|план.*місяц|місячн.*план"
   :quarter #"(?i)quarter(ly)?\s+plan|план.*квартал|квартальн.*план"})

(defn template-for
  "Pick the plan template for a view out of {name id}, as [name id]."
  [view templates]
  (->> templates
       (filter (fn [[name _]] (re-find (get template-patterns view) (str name))))
       (sort-by first)
       first))
