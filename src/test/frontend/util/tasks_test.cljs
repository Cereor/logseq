(ns frontend.util.tasks-test
  (:require [cljs.test :refer [deftest is testing]]
            [frontend.util.tasks :as tasks]))

(def today 20261226)

(defn- journal [day title & {:as m}]
  (merge {:title title :marker "TODO" :journal-day day :page-name (str day)} m))

(defn- section-of [task & [routines]]
  (tasks/section task (or routines #{}) today))

(deftest dates
  (is (= 20270101 (tasks/add-days 20261231 1)))
  (is (= 20240229 (tasks/add-days 20240301 -1)))
  (is (= 7 (tasks/days-between 20261219 today)))
  (is (= 20261228 (tasks/next-monday today)))
  (is (= 20270104 (tasks/next-monday 20261228)) "a Monday moves a full week")
  (is (= today (tasks/iso->day (tasks/day->iso today))))
  (is (nil? (tasks/iso->day "2026-02-31")))
  (is (= today (tasks/js-date->day (tasks/day->js-date today)))))

(deftest week-pages
  (is (= [20261221 20261227] (tasks/week-page-range "2026-W52")))
  (is (= [20251229 20260104] (tasks/week-page-range "2026-w01")))
  (is (nil? (tasks/week-page-range "Weekly Plan"))))

(deftest titles
  (is (= "Paint the fence" (tasks/title "TODO Paint the fence\nSCHEDULED: <2026-12-27 Sun>")))
  (is (= "Pay rent" (tasks/title "DOING [#A] Pay rent")))
  (is (= "" (tasks/title "TODO")))
  (is (= "Читання" (tasks/title "TODO Читання")))
  (is (tasks/placeholder? "[Enter a task here]"))
  (is (tasks/placeholder? ""))
  (is (not (tasks/placeholder? "[[Garden]] ideas"))))

(deftest sections
  (is (= :today (section-of (journal today "Call the bank"))))
  (is (= :missed (section-of (journal 20261219 "Paint the fence"))))
  (is (= :old (section-of (journal 20261101 "Buy a lamp"))))
  (is (= :upcoming (section-of (journal 20261230 "Dentist"))))
  (is (= :now (section-of (journal 20261225 "Fix bike" :marker "DOING"))))
  (is (= :old (section-of (journal 20260101 "Forgotten" :marker "DOING"))))
  (is (= :someday (section-of {:title "Learn Blender" :marker "TODO" :page-name "ideas"})))
  (is (nil? (section-of (journal today "[Enter a task]"))))
  (testing "weekly plan pages last until Sunday"
    (is (= :week (section-of {:title "Read two chapters" :marker "TODO" :page-name "2026-W52"})))
    (is (= :missed (section-of {:title "Read two chapters" :marker "TODO" :page-name "2026-W51"})))
    (is (= :upcoming (section-of {:title "Read two chapters" :marker "TODO" :page-name "2026-W53"}))))
  (testing "postponing wins over the journal day"
    (is (= :upcoming (section-of (journal 20261219 "Paint the fence" :scheduled 20261228))))
    (is (= :missed (section-of (journal 20261219 "Paint the fence" :scheduled 20261224)))))
  (testing "a late repeating task is due now"
    (is (= :today (section-of (journal 20261001 "Clean filter" :scheduled 20261020 :repeated? true))))))

(deftest routines
  (let [routines #{"зарядка"}]
    (is (= :routine (section-of (journal today "Зарядка") routines)))
    (is (nil? (section-of (journal 20261225 "Зарядка") routines)) "yesterday's routine does not nag")
    (is (= :now (section-of (journal today "Зарядка" :marker "DOING") routines)))
    (is (= :upcoming (section-of (journal today "Зарядка" :scheduled 20261227) routines))
        "a routine someone rescheduled is a real task"))
  (let [days (map #(tasks/add-days today (- %)) (range 1 6))
        repeated (map #(journal % "Прогулянка" :marker "DONE") days)]
    (is (= #{"прогулянка" "sweep floor"} (tasks/routine-titles repeated ["Sweep floor"])))
    (is (= #{} (tasks/routine-titles (take 4 repeated) [])))
    (is (= #{} (tasks/routine-titles (repeat 9 (first repeated)) [])) "same day does not count twice")))

(deftest board
  (let [board (tasks/board [(journal today "b" :priority "B")
                            (journal today "a" :priority "A")
                            (journal today "done" :marker "DONE")
                            (journal today "dropped" :marker "CANCELED")
                            (journal 20261224 "older")
                            (journal 20261225 "newer")
                            (journal today "Water Plants")]
                           {:today today :template-titles ["Water plants"]})]
    (is (= ["a" "b"] (map :title (:today board))))
    (is (= ["newer" "older"] (map :title (:missed board))))
    (is (= ["Water Plants"] (map :title (:routine board))))))

(deftest failed-and-progress
  (let [ts [(journal today "x" :marker "CANCELED" :failed-day 20261225)
            (journal today "y" :marker "CANCELED")
            (journal today "z" :marker "CANCELED" :failed-day 20261101)
            (journal today "w" :marker "DONE")
            (journal today "v")
            (journal today "")]]
    (is (= ["x"] (map :title (tasks/failed ts today))))
    (is (= [1 2] (tasks/progress ts today)))))

(deftest outcomes-by-tag
  (is (= :failed (tasks/status {:marker "TODO" :title "Two videos #FAILED"})))
  (is (= :dropped (tasks/status {:marker "TODO" :title "Learn #POSTPOUND"})))
  (is (= :done (tasks/status {:marker "DONE" :title "Ship it #SUCCESS"})))
  (is (= :open (tasks/status {:marker "TODO" :title "Read about #failed-states"})))
  (let [tasks [(journal 20261224 "Two videos #FAILED") (journal 20261224 "Call the bank")]
        board (tasks/board tasks {:today today})]
    (is (= ["Call the bank"] (map :title (:missed board))))
    (is (= [20261224] (map :failed-day (tasks/failed tasks today)))))
  (is (= "TODO Two videos\nx" (tasks/strip-failed-tag "TODO Two videos #FAILED\nx"))))
