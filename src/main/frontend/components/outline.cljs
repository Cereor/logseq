(ns frontend.components.outline
  "Heading outline of the current page, shown in the right sidebar."
  (:require [datascript.core :as d]
            [frontend.context.i18n :refer [t]]
            [frontend.db :as db]
            [frontend.handler.outline :as outline-handler]
            [frontend.handler.tabs :as tabs-handler]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.outline :as outline]
            [goog.object :as gobj]
            [rum.core :as rum]))

(defn- route-page
  "The page entity the main view shows, if it shows one."
  [route-match]
  (when (= :page (get-in route-match [:data :name]))
    (let [name (str (get-in route-match [:path-params :name]))]
      (if-let [block-id (parse-uuid name)]
        (:block/page (db/entity [:block/uuid block-id]))
        (db/entity [:block/name (util/page-name-sanity-lc name)])))))

(defn- use-db-version
  "A number that changes (debounced) whenever the blocks of `page-id` change."
  [repo page-id]
  (let [[version set-version!] (rum/use-state 0)]
    (rum/use-effect!
     (fn []
       (let [listener-key (keyword "frontend.components.outline" (str "page-" page-id "-" (random-uuid)))
             *timer (atom nil)
             conn (db/get-db repo false)]
         (when conn
           (d/listen! conn listener-key
                      (fn [tx-report]
                        (when (outline-handler/touches-page? tx-report page-id)
                          (js/clearTimeout @*timer)
                          (reset! *timer (js/setTimeout #(set-version! inc) 250))))))
         (fn []
           (js/clearTimeout @*timer)
           (when conn (d/unlisten! conn listener-key)))))
     [repo page-id])
    version))

(defn- use-active-heading
  "Uuid of the heading in view, tracked while the main view scrolls."
  [uuids]
  (let [[active set-active!] (rum/use-state nil)]
    (rum/use-effect!
     (fn []
       (let [container (util/app-scroll-container-node)
             *frame (atom nil)
             update! (fn []
                       (reset! *frame nil)
                       (set-active! (outline-handler/active-heading uuids)))
             on-scroll (fn []
                         (when-not @*frame
                           (reset! *frame (js/requestAnimationFrame update!))))]
         (update!)
         (when container
           (.addEventListener container "scroll" on-scroll #js {:passive true}))
         (fn []
           (some-> @*frame js/cancelAnimationFrame)
           (when container
             (.removeEventListener container "scroll" on-scroll)))))
     [uuids])
    active))

(rum/defc outline-entry
  [{:keys [uuid title level total-words]} {:keys [active? has-children? collapsed? on-toggle]}]
  [:div.ls-outline-entry
   {:class (util/classnames [{:is-active active?}])
    :style {:padding-left (str (* level 14) "px")}}
   (if has-children?
     [:button.ls-outline-toggle
      {:on-click (fn [e] (util/stop e) (on-toggle))}
      (ui/rotating-arrow collapsed?)]
     [:span.ls-outline-toggle-spacer])
   [:a.ls-outline-link
    {:title (t :outline/jump-hint)
     :on-mouse-down (fn [e] (when (= 1 (.-button e)) (.preventDefault e)))
     :on-click (fn [e]
                 (cond
                   (gobj/get e "shiftKey")
                   (when-let [block (db/entity [:block/uuid uuid])]
                     (state/sidebar-add-block! (state/get-current-repo) (:db/id block) :block))

                   (tabs-handler/new-tab-click? e)
                   (tabs-handler/open-page-in-new-tab! uuid)

                   :else
                   (outline-handler/jump-to-block! uuid)))
     :on-aux-click (fn [e]
                     (when (= 1 (.-button e))
                       (tabs-handler/open-page-in-new-tab! uuid)))}
    (if (seq title) title [:span.opacity-50 (t :untitled)])]
   (when (pos? total-words)
     [:span.ls-outline-words
      {:title (str (t :outline/words total-words) " · "
                   (t :outline/read-aloud (outline/speaking-time total-words)))}
      (if (>= total-words 1000)
        (str (.toFixed (/ total-words 1000) 1) "k")
        total-words)])])

(rum/defc outline-view
  [repo page]
  (let [page-id (:db/id page)
        version (use-db-version repo page-id)
        {:keys [entries total-words]} (rum/use-memo #(outline-handler/build page-id) [page-id version])
        uuids (rum/use-memo #(mapv :uuid entries) [entries])
        active (use-active-heading uuids)
        [collapsed set-collapsed!] (rum/use-state #{})
        visible (outline/visible-entries entries collapsed)
        index-of (into {} (map-indexed (fn [i e] [(:id e) i]) entries))]
    [:div.ls-outline
     [:div.ls-outline-summary
      [:span
       (t :outline/headings (count entries))
       " · "
       [:span {:title (t :outline/read-aloud (outline/speaking-time total-words))}
        (t :outline/words total-words)]]
      (when (some #(outline/has-children? entries %) (range (count entries)))
        [:span.ls-outline-actions
         [:a {:on-click #(set-collapsed! (set (keep-indexed (fn [i e] (when (outline/has-children? entries i) (:id e)))
                                                            entries)))}
          (t :outline/collapse-all)]
         [:a {:on-click #(set-collapsed! #{})}
          (t :outline/expand-all)]])]
     (if (empty? entries)
       [:div.ls-outline-empty (t :outline/no-headings)]
       [:div.ls-outline-list
        (for [entry visible]
          (let [i (index-of (:id entry))
                has-children? (outline/has-children? entries i)
                collapsed? (contains? collapsed (:id entry))]
            (rum/with-key
              (outline-entry entry {:active? (= active (:uuid entry))
                                    :has-children? has-children?
                                    :collapsed? collapsed?
                                    :on-toggle #(set-collapsed! (if collapsed?
                                                                  (disj collapsed (:id entry))
                                                                  (conj collapsed (:id entry))))})
              (str (:uuid entry)))))])]))

(rum/defc page-outline < rum/reactive
  []
  (let [route-match (state/sub :route-match)
        repo (state/sub :git/current-repo)
        page (route-page route-match)]
    (if page
      ;; an outline bug must never take the whole app down with it
      (ui/catch-error-and-notify
       [:div.ls-outline-empty "The outline could not be built for this page."]
       (rum/with-key (outline-view repo page) (str repo "-" (:db/id page))))
      [:div.ls-outline-empty (t :outline/no-page)])))

;;; The headings button in the top bar

(rum/defc headings-menu
  "A list to jump from: a popover under the top bar, a bottom sheet on phones."
  [close!]
  (let [phone? (state/mobile?)
        sections (rum/use-memo #(vec (outline-handler/sections)) [])
        entries (mapcat :entries sections)
        active (rum/use-memo #(outline-handler/current-heading (mapv :uuid entries)) [])]
    (rum/use-layout-effect!
     (fn []
       (some-> (js/document.querySelector ".ls-headings-item.is-active")
               (.scrollIntoView #js {:block "center"}))
       (let [on-key (fn [e] (when (= "Escape" (.-key e)) (util/stop e) (close!)))]
         (.addEventListener js/window "keydown" on-key true)
         #(.removeEventListener js/window "keydown" on-key true)))
     [])
    [:div.ls-headings-backdrop
     {:class (when phone? "ls-sheet-backdrop")
      :on-click close!}
     [:div.ls-headings
      {:class (when phone? "ls-sheet")
       :on-click util/stop-propagation}
      (if (seq entries)
        (for [[i {:keys [title entries]}] (map-indexed vector sections)]
          [:div {:key i}
           (when title [:div.ls-headings-day title])
           (for [{:keys [uuid title level]} entries]
             [:button.ls-headings-item
              {:key (str uuid)
               :class (when (= uuid active) "is-active")
               :style {:padding-left (str (+ 12 (* level 16)) "px")}
               :on-click (fn [] (close!) (outline-handler/jump-to-block! uuid))}
              (if (seq title) title (t :untitled))])])
        [:div.ls-headings-empty (t :outline/no-headings)])
      (when-not phone?
        [:div.ls-headings-footer
         [:span (t :outline/keys-hint)]
         [:button {:on-click (fn []
                               (close!)
                               (state/sidebar-add-block! (state/get-current-repo) "outline" :outline))}
          (t :outline/keep-open)]])]]))

(rum/defcs headings-button < rum/reactive
  (rum/local false ::open?)
  [state]
  (let [*open? (::open? state)
        route (state/sub [:route-match :data :name])]
    (when (contains? #{:page :home :all-journals} route)
      [:<>
       [:button.button.icon.ls-headings-button
        {:title (t :outline/button)
         :aria-label (t :outline/button)
         :aria-expanded @*open?
         :on-click #(swap! *open? not)}
        (ui/icon "list-details" {:size ui/icon-size})]
       (when @*open?
         (ui/portal (headings-menu #(reset! *open? false))))])))
