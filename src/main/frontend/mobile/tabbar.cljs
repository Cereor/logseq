(ns frontend.mobile.tabbar
  "Bottom tabs and the + button on phones."
  (:require [frontend.context.i18n :refer [t]]
            [frontend.db :as db]
            [frontend.db.model :as db-model]
            [frontend.config :as config]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.route :as route-handler]
            [frontend.handler.tasks :as tasks-handler]
            [frontend.mobile.footer :as footer]
            [frontend.mobile.record :as record]
            [frontend.mobile.util :as mobile-util]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [rum.core :as rum]))

(defn phone? []
  (and (state/mobile?) (not (mobile-util/native-ipad?))))

(def ^:private tab-routes #{:home :all-journals :notes :tasks :page})

(defn- journal-route? [route-name]
  (contains? #{:home :all-journals} route-name))

(defn- new-task! []
  (route-handler/redirect! {:to :tasks})
  ;; focus has to wait for the page
  (js/setTimeout #(some-> (js/document.getElementById "ls-task-add-input") .focus) 100))

(defn- new-block-on-page! []
  (if-let [page (state/get-current-page)]
    (editor-handler/api-insert-new-block! "" (merge (if (util/uuid-string? page)
                                                      {:block-uuid (uuid page)}
                                                      {:page page})
                                                    {:edit-block? true
                                                     :replace-empty-target? true}))
    (tasks-handler/write-diary!)))

(defn- add! [route-name]
  (case route-name
    :notes (route-handler/redirect! {:to :note-new})
    :tasks (new-task!)
    :page (new-block-on-page!)
    (tasks-handler/write-diary!)))

(defn- insert-template-today! [template-id]
  (let [page-name (tasks-handler/ensure-today-journal!)
        page (db/entity [:block/name page-name])
        blocks (db-model/sort-by-left (:block/_parent page) page {:check? false})
        target (if-let [block (last blocks)]
                 (db/pull (:db/id block))
                 (editor-handler/api-insert-new-block! "" {:page page-name :edit-block? false}))]
    (route-handler/go-to-journals!)
    (editor-handler/insert-template! nil template-id {:target (db/pull [:block/uuid (:block/uuid target)])
                                                      :sibling? true
                                                      :replace-empty-target? true})))

(rum/defc add-sheet
  [close!]
  (let [item (fn [icon label f]
               [:button.ls-sheet-item
                {:key label
                 :on-click (fn [] (close!) (f))}
                (ui/icon icon {:size 20}) [:span label]])
        templates (sort-by first (db-model/get-all-templates))]
    [:div.ls-sheet-backdrop
     {:on-click close!}
     [:div.ls-sheet {:on-click util/stop-propagation}
      (item "note" (t :notes/new) #(route-handler/redirect! {:to :note-new}))
      (item "checkbox" (t :tasks/new) new-task!)
      (item "pencil" (t :mobile-tabs/diary) (fn []
                                              (route-handler/go-to-journals!)
                                              (tasks-handler/write-diary!)))
      (when (mobile-util/native-platform?)
        (item "microphone" (t :mobile-tabs/voice) (fn []
                                                    (reset! footer/*record-start (js/Date.now))
                                                    (record/start-recording))))
      (item "file-text" (t :mobile-tabs/document-mode) state/toggle-document-mode!)
      (when (seq templates)
        [:<>
         [:div.ls-sheet-label (t :mobile-tabs/templates)]
         (for [[title id] templates]
           (item "template" title #(insert-template-today! id)))])]]))

(rum/defcs add-button <
  (rum/local false ::sheet?)
  [state route-name]
  (let [*sheet? (::sheet? state)]
    [:<>
     [:button.ls-fab
      {:aria-label (t :mobile-tabs/add)
       :title (t :mobile-tabs/add)
       :on-click #(when-not @*sheet? (add! route-name))
       :on-context-menu (fn [e]
                          ;; a long press on Android
                          (util/stop e)
                          (reset! *sheet? true))}
      (ui/icon "plus" {:size 28})]
     (when @*sheet?
       (ui/portal (add-sheet #(reset! *sheet? false))))]))

(rum/defc tabbar < rum/reactive
  []
  (let [route-name (state/sub [:route-match :data :name])
        recording? (not= "NONE" (or (state/sub :editor/record-status) "NONE"))]
    (when (and (contains? tab-routes route-name)
               (not (state/sub :editor/editing?))
               (state/sub :mobile/show-tabbar?)
               (state/get-current-repo)
               (not (and (mobile-util/native-platform?) (config/demo-graph?))))
      (let [tab (fn [icon label active? f]
                  [:button.ls-tab-item
                   {:class (when active? "active")
                    :aria-current (when active? "page")
                    :on-click f}
                   (ui/icon icon {:size 24})
                   [:span label]])]
        [:<>
         (when-not recording? (add-button route-name))
         [:nav.ls-mobile-tabs
          (tab "notes" (t :notes/title) (= :notes route-name)
               #(route-handler/redirect! {:to :notes}))
          (tab "calendar" (t :mobile-tabs/journal) (journal-route? route-name)
               route-handler/go-to-journals!)
          (tab "checkbox" (t :tasks/title) (= :tasks route-name)
               #(route-handler/redirect! {:to :tasks}))
          (if recording?
            [:div.ls-tab-item.active (footer/audio-record-cp)]
            (tab "search" (t :mobile-tabs/search) false
                 (fn []
                   (state/set-left-sidebar-open! false)
                   (state/pub-event! [:go/search]))))]]))))
