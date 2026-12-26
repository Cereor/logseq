(ns frontend.components.planner
  "The planner: a week, month or quarter with its plan page and the tasks of
  every day. Tasks can be dragged onto another day."
  (:require [clojure.string :as string]
            [frontend.components.block :as component-block]
            [frontend.components.page :as page]
            [frontend.components.tasks :as tasks-cp]
            [frontend.context.i18n :refer [t]]
            [frontend.db-mixins :as db-mixins]
            [frontend.handler.planner :as planner-handler]
            [frontend.handler.route :as route-handler]
            [frontend.handler.tasks :as tasks-handler]
            [frontend.state :as state]
            [frontend.storage :as storage]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.notes :as notes-util]
            [frontend.util.planner :as planner]
            [frontend.util.tasks :as tasks]
            [rum.core :as rum]))

;; Global, so that coming back from a journal shows the same place
(defonce ^:private *view
  (atom (or (some-> (storage/get "ls-planner-view") keyword) :week)))
(defonce ^:private *day (atom nil))

(def ^:private task-mime "application/x-ls-task")

(defn- show!
  ([view] (show! view @*day))
  ([view day]
   (storage/set "ls-planner-view" (name view))
   (reset! *day day)
   (reset! *view view)))

;;; Dates in the app's language

(defn- format-day [day opts]
  (let [d (tasks/day->js-date day)
        lang (some-> (state/sub :preferred-language) name)]
    (try
      (.toLocaleDateString d (or lang js/undefined) (clj->js opts))
      (catch :default _
        (.toLocaleDateString d js/undefined (clj->js opts))))))

(defn- weekday-name [day]
  (format-day day {:weekday "short"}))

(defn- day-number [day]
  (rem day 100))

(defn- period-title [{:keys [view number start]}]
  (case view
    :week (t :planner/week-n number)
    :month (format-day start {:month "long" :year "numeric"})
    :quarter (t :planner/quarter-n number (quot start 10000))))

(defn- period-dates [{:keys [view start end]}]
  (let [opts {:month (if (= view :week) "long" "short") :day "numeric"}]
    (when-not (= view :month)
      (str (format-day start opts) " – " (format-day end opts)))))

(defn- plain-title
  "Without the tags that only repeat what the status shows."
  [title]
  (string/trim (string/replace (notes-util/plain-text title) #"(?i)\s*#(failed|success)(?![\w-])" "")))

(defn- open-journal! [day]
  (route-handler/redirect-to-page! (tasks-handler/journal-title day)))

;;; Tasks

(defn- status-class
  "Prefixed, because Logseq styles a bare `done` itself."
  [status]
  (str "is-" (name status)))

(rum/defcs task-item <
  (rum/local false ::open?)
  [state {:keys [uuid title status priority postponed] :as task} today]
  (let [*open? (::open? state)
        done? (= :done status)]
    [:div.ls-plan-task
     {:class (status-class status)
      :draggable true
      :on-drag-start (fn [e]
                       (.stopPropagation e)
                       (.setData (.-dataTransfer e) task-mime (str uuid))
                       (set! (.. e -dataTransfer -effectAllowed) "move"))}
     [:div.ls-plan-task-main
      (if (contains? #{:failed :dropped} status)
        [:span.ls-plan-check (ui/icon (if (= status :failed) "x" "minus") {:size 12})]
        (let [label (t (if done? :planner/undo :tasks/done))]
          [:button.ls-plan-check
           {:title label
            :aria-label (str label ": " title)
            :on-click #(if done? (tasks-handler/undone! task) (tasks-handler/done! task))}
           (ui/icon "check" {:size 12})]))
      [:button.ls-plan-text
       {:aria-expanded @*open?
        :on-click #(swap! *open? not)}
       (when priority [:span.ls-task-priority {:class (str "p-" priority)} priority])
       (plain-title title)
       (when (pos? postponed)
         [:span.ls-plan-postponed {:title (t :tasks/postponed-times postponed)} (str " ×" postponed)])]]
     (when @*open?
       (tasks-cp/task-actions task today #(reset! *open? false)))]))

(defn- drop-day!
  "Handles a planner task as well as a block dragged out of a plan."
  [e day]
  (let [uuid (.getData (.-dataTransfer e) task-mime)
        block @component-block/*dragging-block]
    (cond
      (not (string/blank? uuid)) (tasks-handler/move-block! (parse-uuid uuid) day)
      (:block/uuid block) (tasks-handler/move-block! (:block/uuid block) day))
    (reset! component-block/*dragging-block nil)))

(defn- accepts? [e]
  (or (some #(= task-mime %) (array-seq (.. e -dataTransfer -types)))
      (some? @component-block/*dragging-block)))

(defn- drop-target
  "Attributes that let tasks be dropped on a day."
  [day over? set-over!]
  {:on-drag-over (fn [e]
                   (when (accepts? e)
                     (.preventDefault e)
                     (when-not over? (set-over! true))))
   :on-drag-leave (fn [e]
                    (when-not (some->> (.-relatedTarget e) (.contains (.-currentTarget e)))
                      (set-over! false)))
   :on-drop (fn [e]
              (util/stop e)
              (set-over! false)
              (drop-day! e day))})

(rum/defc add-task
  [day]
  (let [[open? set-open!] (rum/use-state false)
        [text set-text!] (rum/use-state "")
        add! (fn []
               (tasks-handler/add! text day)
               (set-text! ""))]
    (if open?
      ;; global shortcuts would eat letters and line breaks
      [:div.ls-plan-add {:on-key-down util/stop-propagation}
       [:input
        {:auto-focus true
         :placeholder (t :planner/add-task)
         :value text
         :enter-key-hint "done"
         :on-change #(set-text! (util/evalue %))
         :on-blur (fn []
                    (add!)
                    (set-open! false))
         :on-key-down (fn [e]
                        (case (.-key e)
                          "Enter" (when-not (util/goog-event-is-composing? e true)
                                    (util/stop e)
                                    (add!))
                          "Escape" (do (set-text! "")
                                       (set-open! false))
                          nil))}]]
      [:button.ls-plan-add
       {:aria-label (str (t :planner/add-task) ", " (format-day day {:month "long" :day "numeric"}))
        :on-click #(set-open! true)}
       (ui/icon "plus" {:size 14}) [:span (t :planner/add-task)]])))

(rum/defc day-card
  "`full-title?` when the card stands on its own instead of in a week."
  [day {:keys [tasks routine]} today full-title?]
  (let [[over? set-over!] (rum/use-state false)
        [done total] routine]
    [:section.ls-plan-day
     (merge {:class (util/classnames [{:today (= day today)
                                       :past (< day today)
                                       :weekend (<= 5 (tasks/weekday day))
                                       :over over?}])
             :data-day day}
            (drop-target day over? set-over!))
     [:button.ls-plan-day-title
      {:title (t :planner/open-journal)
       :on-click #(open-journal! day)}
      (if full-title?
        [:span.number (format-day day {:weekday "long" :month "long" :day "numeric"})]
        [:<>
         [:span (weekday-name day)]
         [:span.number (day-number day)]])
      (when (pos? (or total 0))
        [:span.routine (t :planner/routine done total)])]
     (for [task tasks]
       (rum/with-key (task-item task today) (:id task)))
     (rum/with-key (add-task day) (str "add-" day))]))

(defn- totals-line [totals]
  (let [parts (keep (fn [[k label]]
                      (when-let [n (get totals k)]
                        [:span {:key k :class (status-class k)} (t label n)]))
                    [[:open :planner/n-open] [:done :planner/n-done] [:failed :planner/n-failed]])]
    [:div.ls-plan-totals parts]))

;;; Plan pages

(rum/defc plan-panel
  "The plan page itself, editable in place."
  [repo {:keys [view page end] :as period} today]
  (let [entity (planner-handler/plan-page page)
        hidden (when entity (planner-handler/generated-sections entity))]
    [:section.ls-plan-page
     [:div.ls-plan-page-title
      [:span.flex-1 (t :planner/plan) ": " (period-title period)]
      (when entity
        [:button {:on-click #(route-handler/redirect-to-page! page)
                  :title (when (seq hidden) (t :planner/hidden-sections))}
         (t :planner/open-page)])]
     (if entity
       (rum/with-key
         (page/page-blocks-cp repo entity
                              {:sidebar? true
                               :hidden-block-ids hidden})
         page)
       (let [[template-name template-id] (planner-handler/template view)]
         [:div.ls-plan-empty
          [:span (t :planner/no-plan)]
          (when (<= today end)
            [:<>
             (when template-id
               [:button.ls-chip.active
                {:on-click #(planner-handler/create-plan! page template-id)}
                (t :planner/from-template (string/trim template-name))])
             [:button.ls-chip
              {:on-click #(planner-handler/create-plan! page nil)}
              (t :planner/start-empty)]])]))]))

(rum/defc leftovers
  "Goals of the period before this one that are still open."
  [tasks view day today]
  (let [previous (planner/period view (planner/shift view day -1))
        items (planner/leftovers tasks (:page previous))]
    (when (seq items)
      [:section.ls-plan-leftovers
       [:div.ls-plan-page-title (t :planner/leftovers (period-title previous))]
       (for [task items]
         (rum/with-key (task-item task today) (:id task)))])))

;;; Views

(rum/defc week-view
  [repo {:keys [tasks]} days day today]
  (let [period (planner/period :week day)]
    [:<>
     [:div.ls-plan-top
      (plan-panel repo period today)
      (when (<= (:start period) today)
        (leftovers tasks :week day today))]
     [:div.ls-plan-week {:class (when (<= (:start period) today (:end period)) "current")}
      (for [d (planner/week-days day)]
        (rum/with-key (day-card d (get days d) today false) d))]]))

(rum/defc month-cell
  [day {:keys [tasks routine]} {:keys [today selected? other-month? on-select]}]
  (let [[over? set-over!] (rum/use-state false)
        [done total] routine
        shown 3]
    [:button.ls-plan-cell
     (merge {:class (util/classnames [{:today (= day today)
                                       :selected selected?
                                       :other other-month?
                                       :weekend (<= 5 (tasks/weekday day))
                                       :over over?}])
             :data-day day
             :aria-pressed (boolean selected?)
             :aria-label (str (format-day day {:month "long" :day "numeric"}) ", " (count tasks))
             :on-click #(on-select day)}
            (drop-target day over? set-over!))
     [:span.number (day-number day)]
     (when (pos? (or total 0))
       [:span.routine-bar {:title (t :planner/routine done total)}
        [:i {:style {:width (str (* 100 (/ done total)) "%")}}]])
     [:span.lines
      (for [{:keys [id title status]} (take shown tasks)]
        [:span.line {:key id :class (status-class status)}
         (plain-title title)])
      (when (> (count tasks) shown)
        [:span.more (t :planner/more-tasks (- (count tasks) shown))])]
     [:span.dots
      (for [{:keys [id status]} (take 4 tasks)]
        [:i {:key id :class (status-class status)}])]]))

(rum/defc week-goals
  "A week's goals, below its row of days."
  [week on-week]
  (let [goals (planner-handler/goals (:page (planner/period :week (first week))))]
    (when (seq goals)
      [:button.ls-plan-goals {:on-click #(on-week (first week))}
       (for [{:keys [id title status]} goals]
         [:span {:key id :class (status-class status)}
          (ui/icon (case status :done "check" :failed "x" :dropped "minus" "square") {:size 12})
          (plain-title title)])])))

(rum/defc month-grid
  [days month {:keys [today selected on-select on-week mini?]}]
  [:div.ls-plan-month {:class (when mini? "mini")}
   [:span.head]
   (for [d (planner/week-days month)]
     [:span.head {:key d} (weekday-name d)])
   (for [week (planner/month-grid month)]
     [:<> {:key (first week)}
      [:button.week
       {:aria-label (t :planner/week-n (second (planner/iso-week (first week))))
        :title (t :planner/week-n (second (planner/iso-week (first week))))
        :on-click #(on-week (first week))}
       (second (planner/iso-week (first week)))]
      (for [d week]
        (rum/with-key
          (month-cell d (get days d) {:today today
                                      :selected? (= d selected)
                                      :other-month? (not (planner/in-month? d month))
                                      :on-select on-select})
          d))
      (when-not mini?
        (week-goals week on-week))])])

(rum/defc month-view
  [repo {:keys [tasks]} days day today]
  (let [period (planner/period :month day)]
    [:div.ls-plan-split
     (month-grid days (:start period)
                 {:today today
                  :selected day
                  :on-select #(show! :month %)
                  :on-week #(show! :week %)})
     [:div.ls-plan-side
      (rum/with-key (day-card day (get days day) today true) day)
      (plan-panel repo period today)
      (when (<= (:start period) today)
        (leftovers tasks :month day today))]]))

(rum/defc quarter-view
  [repo {:keys [tasks]} days day today]
  (let [period (planner/period :quarter day)]
    [:<>
     [:div.ls-plan-top
      (plan-panel repo period today)
      (when (<= (:start period) today)
        (leftovers tasks :quarter day today))]
     [:div.ls-plan-quarter
      (for [month (planner/quarter-months day)]
        (let [month-period (planner/period :month month)]
          [:div.ls-plan-quarter-month {:key month}
           [:button.ls-plan-month-title {:on-click #(show! :month month)}
            (format-day month {:month "long"})]
           (totals-line (planner/totals days month-period))
           (month-grid days month {:today today
                                   :mini? true
                                   :on-select #(show! :month %)
                                   :on-week #(show! :week %)})
           (plan-panel repo month-period today)]))]]))

(rum/defcs planner-view < rum/reactive
  (db-mixins/graph-query ::tasks tasks-handler/load-tasks)
  [state repo]
  (let [_ (state/sub :today)
        view (rum/react *view)
        today (tasks-handler/today)
        day (or (rum/react *day) today)
        data @(::tasks state)
        days (planner/days data)
        period (planner/period view day)
        go! (fn [n]
              (let [start (planner/shift view day n)
                    {:keys [start end]} (planner/period view start)]
                (show! view (if (<= start today end) today start))))]
    [:div.ls-planner
     [:div.ls-plan-header
      [:div.ls-plan-heading
       [:h1.title (period-title period)]
       [:span.dates (period-dates period)]
       (totals-line (planner/totals days period))]
      [:div.ls-plan-controls
       [:div.ls-plan-views
        (for [v planner/views]
          [:button {:key v
                    :class (when (= v view) "active")
                    :aria-pressed (= v view)
                    :on-click #(show! v)}
           (t (keyword "planner" (name v)))])]
       [:button.nav {:title (t :planner/previous) :aria-label (t :planner/previous) :on-click #(go! -1)}
        (ui/icon "chevron-left" {:size 20})]
       [:button.nav.wide {:on-click #(show! view nil)} (t :planner/today)]
       [:button.nav {:title (t :planner/next) :aria-label (t :planner/next) :on-click #(go! 1)}
        (ui/icon "chevron-right" {:size 20})]]]
     (case view
       :month (month-view repo data days day today)
       :quarter (quarter-view repo data days day today)
       (week-view repo data days day today))]))

(rum/defc planner-page < rum/reactive
  []
  (when-let [repo (state/sub :git/current-repo)]
    (rum/with-key (planner-view repo) repo)))
