(ns frontend.util.planner-test
  (:require [cljs.test :refer [deftest is testing]]
            [frontend.util.planner :as planner]
            [frontend.util.tasks :as tasks]))

(deftest periods
  (is (= {:view :week :number 52 :start 20261221 :end 20261227 :page "2026-W52"}
         (planner/period :week 20261226)))
  (is (= {:view :month :start 20261201 :end 20261231 :page "2026-12"}
         (planner/period :month 20261226)))
  (is (= {:view :quarter :number 4 :start 20261001 :end 20261231 :page "2026/Q4"}
         (planner/period :quarter 20261226)))
  (is (= 20280229 (:end (planner/period :month 20280210))))
  (testing "weeks around new year"
    (is (= "2026-W53" (:page (planner/period :week 20270103))))
    (is (= "2027-W01" (:page (planner/period :week 20270104))))
    (is (= "2026-W01" (:page (planner/period :week 20251229)))))
  (testing "agrees with the range the Tasks page reads from a week page"
    (doseq [day [20241230 20260105 20261226 20270101 20281231]]
      (let [{:keys [page start end]} (planner/period :week day)]
        (is (= [start end] (tasks/week-page-range page)))))))

(deftest shifting
  (is (= 20261228 (planner/shift :week 20261226 1)))
  (is (= 20270101 (planner/shift :month 20261231 1)))
  (is (= 20261101 (planner/shift :month 20261231 -1)))
  (is (= 20270101 (planner/shift :quarter 20261115 1)))
  (is (= 20260701 (planner/shift :quarter 20261115 -1)))
  (is (= [20261001 20261101 20261201] (planner/quarter-months 20261226))))

(deftest month-grid
  (let [grid (planner/month-grid 20261226)]
    (is (= 5 (count grid)))
    (is (= 20261130 (ffirst grid)))
    (is (= 20270103 (last (last grid)))))
  (is (= 4 (count (planner/month-grid 20270215))) "a February that starts on Monday"))

(deftest plan-pages
  (is (every? planner/period-page? ["2026-W52" "2026-w6" "2026-11" "2026/Q4" "2026"
                                    "Week 05 2026" "Mar 2026" "February-2026"]))
  (is (not-any? planner/period-page? ["Color theory" "2026-12-26 trip" "20265" "Q4" "Marble 2026" "Trip in May 2026"])))

(deftest goals
  (is (= :done (planner/goal-status {:title "Own channel #SUCCESS"})))
  (is (= :failed (planner/goal-status {:title "Two shorts #FAILED"})))
  (is (= :open (planner/goal-status {:title "Garage #IN-PROGRESS"})))
  (is (= :open (planner/goal-status {:marker "TODO" :title "Repeat last #SUCCESS"}))))

(deftest tasks-by-day
  (let [task (fn [day title & {:as m}]
               (merge {:title title :marker "TODO" :journal-day day :page-name (str day)} m))
        days (planner/days {:template-titles #{"Stretch"}
                            :tasks [(task 20261221 "Stretch" :marker "DONE")
                                    (task 20261221 "Stretch")
                                    (task 20261221 "[hint]")
                                    (task 20261221 "Paint" :marker "DONE")
                                    (task 20261221 "Call the bank")
                                    (task 20261221 "Fix a lamp #FAILED")
                                    (task 20261221 "Buy glue" :scheduled 20261224)
                                    {:title "Goal" :marker "TODO" :page-name "2026-W52"}]})]
    (is (= #{20261221 20261224} (set (keys days))))
    (is (= [1 2] (get-in days [20261221 :routine])))
    (is (= ["Call the bank" "Paint" "Fix a lamp #FAILED"] (map :title (get-in days [20261221 :tasks]))))
    (is (= {:open 2 :done 1 :failed 1} (planner/totals days (planner/period :week 20261221))))))

(deftest leftovers
  (is (= ["Goal"]
         (map :title (planner/leftovers
                      [{:title "Goal" :marker "TODO" :page-name "2026-W51"}
                       {:title "Lost #FAILED" :marker "TODO" :page-name "2026-W51"}
                       {:title "Won" :marker "DONE" :page-name "2026-W51"}
                       {:title "Planned" :marker "TODO" :page-name "2026-W51" :scheduled 20261224}
                       {:title "Other" :marker "TODO" :page-name "2026-W50"}]
                      "2026-W51")))))

(deftest templates
  (let [names {"2. Idea Day (weekly batching)" 1 "4. Weekly Plan " 2 "6. Monthly Plan" 3}]
    (is (= 2 (second (planner/template-for :week names))))
    (is (= 3 (second (planner/template-for :month names))))
    (is (nil? (planner/template-for :quarter names)))))
