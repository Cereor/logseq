(ns frontend.components.tasks
  "The Tasks page: what to do now, what was missed, and what comes next."
  (:require [clojure.string :as string]
            [frontend.components.notes :as notes]
            [frontend.context.i18n :refer [t]]
            [frontend.db-mixins :as db-mixins]
            [frontend.handler.route :as route-handler]
            [frontend.handler.tasks :as tasks-handler]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.notes :as notes-util]
            [frontend.util.tasks :as tasks]
            [rum.core :as rum]))

(defn- day-label [day today]
  (case (tasks/days-between today day)
    0 (t :tasks/today)
    1 (t :tasks/tomorrow)
    -1 (t :tasks/yesterday)
    (notes/format-date (.getTime (tasks/day->js-date day)))))

(defn- open-task! [{:keys [uuid]}]
  (route-handler/redirect-to-page! uuid))

(rum/defc postpone-actions
  [task today close!]
  (let [to! (fn [day] (close!) (tasks-handler/postpone! task day))]
    [:div.ls-task-actions
     [:button {:on-click #(to! (tasks/add-days today 1))} (t :tasks/tomorrow)]
     [:button {:on-click #(to! (tasks/add-days today 3))} (t :tasks/in-3-days)]
     [:button {:on-click #(to! (tasks/next-monday today))} (t :tasks/next-week)]
     [:label.ls-task-date
      (ui/icon "calendar" {:size 16})
      [:input {:type "date"
               :aria-label (t :tasks/pick-date)
               :min (tasks/day->iso today)
               :on-change (fn [e]
                            (when-let [day (tasks/iso->day (util/evalue e))]
                              (when (>= day today) (to! day))))}]]]))

(rum/defcs task-actions <
  (rum/local false ::postpone?)
  "What can be done with a task besides finishing it."
  [state {:keys [day] :as task} today close!]
  (let [*postpone? (::postpone? state)
        run (fn [f] (fn [] (close!) (f task)))]
    (cond
      @*postpone?
      (postpone-actions task today close!)

      (contains? #{:done :failed :dropped} (tasks/status task))
      [:div.ls-task-actions
       (when (= :failed (tasks/status task))
         [:button {:on-click (run tasks-handler/reopen!)} (t :tasks/reopen)])
       [:button {:on-click #(open-task! task)} (t :tasks/open)]]

      :else
      [:div.ls-task-actions
       (when (and day (< day today))
         [:button {:on-click (run #(tasks-handler/postpone! % today))} (t :tasks/do-today)])
       [:button {:on-click #(reset! *postpone? true)} (t :tasks/postpone)]
       [:button.fail {:on-click (run tasks-handler/fail!)} (t :tasks/failed)]
       [:button {:on-click (run tasks-handler/drop!)} (t :tasks/drop)]
       [:button {:on-click #(open-task! task)} (t :tasks/open)]])))

(rum/defcs task-row <
  (rum/local false ::open?)
  [state {:keys [title marker priority day postponed section] :as task} today]
  (let [*open? (::open? state)
        doing? (contains? tasks/doing-markers marker)
        source (when (not= title (:page-name task)) (:page-name task))]
    [:div.ls-task {:class (util/classnames [{:doing doing? :open @*open?}])}
     [:div.ls-task-main
      [:button.ls-task-check
       {:title (t :tasks/done)
        :aria-label (str (t :tasks/done) ": " title)
        :on-click #(tasks-handler/done! task)}
       (ui/icon "check" {:size 14})]
      [:button.ls-task-text
       {:aria-expanded @*open?
        :on-click #(swap! *open? not)}
       [:span.ls-task-title
        (when priority [:span.ls-task-priority {:class (str "p-" priority)} priority])
        (notes-util/plain-text title)]
       [:span.ls-task-meta
        (when (and day (not (contains? #{:today :routine} section)))
          [:span {:class (when (= section :missed) "late")} (day-label day today)])
        (when-not (:journal-day task) [:span source])
        (when (pos? postponed) [:span (t :tasks/postponed-times postponed)])]]
      [:button.ls-task-start
       {:title (t (if doing? :tasks/pause :tasks/start))
        :aria-label (t (if doing? :tasks/pause :tasks/start))
        :on-click #(tasks-handler/toggle-doing! task)}
       (ui/icon (if doing? "player-pause" "player-play") {:size 18})]]
     (when @*open?
       (task-actions task today #(reset! *open? false)))]))

(rum/defcs section-cp <
  (rum/local nil ::toggled)
  [state {:keys [label hint tasks class]} opts row-fn]
  (when (seq tasks)
    (let [*toggled (::toggled state)
          collapsed? (if (nil? @*toggled) (boolean (:collapsed? opts)) @*toggled)]
      [:section.ls-task-section {:class class}
       [:button.ls-task-section-title
        {:aria-expanded (not collapsed?)
         :on-click #(reset! *toggled (not collapsed?))}
        (ui/icon (if collapsed? "chevron-right" "chevron-down") {:size 16})
        [:span label]
        [:span.count (count tasks)]]
       (when-not collapsed?
         [:<>
          (when hint [:p.ls-task-hint hint])
          (for [task (take 100 tasks)]
            (rum/with-key (row-fn task) (:id task)))])])))

(rum/defc failed-row
  [{:keys [title failed-day] :as task} today]
  [:div.ls-task.failed
   [:div.ls-task-main
    [:span.ls-task-cross (ui/icon "x" {:size 14})]
    [:button.ls-task-text {:on-click #(open-task! task)}
     [:span.ls-task-title (notes-util/plain-text title)]
     [:span.ls-task-meta [:span (day-label failed-day today)]]]
    [:button.ls-task-start
     {:title (t :tasks/reopen)
      :aria-label (t :tasks/reopen)
      :on-click #(tasks-handler/reopen! task)}
     (ui/icon "arrow-back-up" {:size 18})]]])

(rum/defcs add-task < (rum/local "" ::text)
  [state]
  (let [*text (::text state)
        add! (fn []
               (tasks-handler/add! @*text)
               (reset! *text ""))]
    [:div.ls-task-add
     {:on-key-down util/stop-propagation}
     [:input#ls-task-add-input
      {:placeholder (t :tasks/add-placeholder)
       :value @*text
       :enter-key-hint "done"
       :on-change #(reset! *text (util/evalue %))
       :on-key-down (fn [e]
                      (when (and (= "Enter" (.-key e)) (not (util/goog-event-is-composing? e true)))
                        (util/stop e)
                        (add!)))}]
     [:button {:on-click add!
               :disabled (string/blank? @*text)
               :aria-label (t :tasks/add)}
      (ui/icon "plus" {:size 20})]]))

(rum/defcs tasks-view < rum/reactive
  (db-mixins/graph-query ::tasks tasks-handler/load-tasks)
  [state _repo]
  (let [_ (state/sub :today)
        today (tasks-handler/today)
        {:keys [tasks template-titles]} @(::tasks state)
        board (tasks/board tasks {:today today :template-titles template-titles})
        [done total] (tasks/progress tasks today)
        row #(task-row % today)
        section (fn [k label & [{:keys [hint class] :as opts}]]
                  (rum/with-key
                    (section-cp {:label label :hint hint :class class :tasks (get board k)} opts row)
                    k))]
    [:div.ls-tasks
     [:h1.title (t :tasks/title)]
     (when (pos? total)
       [:div.ls-task-progress
        [:div.bar [:div {:style {:width (str (* 100 (/ done total)) "%")}}]]
        [:span (t :tasks/progress done total)]])
     (add-task)
     (when (every? empty? (vals (select-keys board [:now :today :missed :week])))
       [:div.ls-notes-empty [:p (t :tasks/empty)]])
     (section :now (t :tasks/now) {:class "now"})
     (section :missed (t :tasks/missed) {:class "missed" :hint (t :tasks/missed-hint)})
     (section :today (t :tasks/today))
     (section :week (t :tasks/this-week))
     (section :routine (t :tasks/routine))
     (section :upcoming (t :tasks/upcoming))
     (section :someday (t :tasks/someday) {:collapsed? true})
     (section :old (t :tasks/old) {:collapsed? true})
     (rum/with-key
       (section-cp {:label (t :tasks/failed) :tasks (tasks/failed tasks today)}
                   {:collapsed? true}
                   #(failed-row % today))
       :failed)]))

(rum/defc tasks-page < rum/reactive
  []
  (when-let [repo (state/sub :git/current-repo)]
    (rum/with-key (tasks-view repo) repo)))
