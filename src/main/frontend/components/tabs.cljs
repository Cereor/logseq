(ns frontend.components.tabs
  "The native tab bar shown under the header."
  (:require [clojure.string :as string]
            [frontend.context.i18n :refer [t]]
            [frontend.db :as db]
            [frontend.db.model :as model]
            [frontend.handler.common :as common-handler]
            [frontend.handler.route :as route-handler]
            [frontend.handler.tabs :as tabs-handler]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.outline :as outline]
            [rum.core :as rum]))

(def ^:private tab-mime "application/x-logseq-tab")

(defn- page-entity [name]
  (db/entity [:block/name (util/page-name-sanity-lc name)]))

(defn- block-info [id]
  (let [block (db/entity [:block/uuid (uuid id)])
        title (some-> (:block/content block) outline/heading-title)]
    {:title (if (string/blank? title) (t :tab-bar/block) title)
     :icon "point"}))

(defn- page-info [name]
  (let [page (page-entity name)
        emoji (get-in page [:block/properties :icon])]
    {:title (if page (util/get-page-original-name page) name)
     :icon (if (:block/journal? page) "calendar" "page")
     :extension? (not (:block/journal? page))
     :emoji (when (and (string? emoji) (not (string/blank? emoji))) emoji)}))

(defn tab-info
  "Title and icon for a tab's route."
  [{:keys [to path-params]}]
  (let [name (some-> (:name path-params) str)]
    (case to
      (:page :page-block)
      (cond
        (string/blank? name) {:title "Logseq" :icon "file"}
        (and (util/uuid-string? name) (db/entity [:block/uuid (uuid name)])) (block-info name)
        :else (page-info name))

      :whiteboard
      {:title (if (model/untitled-page? name)
                (t :untitled)
                (:title (page-info name)))
       :icon "whiteboard"
       :extension? true}

      :home {:title (t :left-side-bar/journals) :icon "calendar"}
      :all-journals {:title (t :all-journals) :icon "calendar"}
      :all-pages {:title (t :all-pages) :icon "files"}
      :whiteboards {:title (t :whiteboards) :icon "whiteboard" :extension? true}
      :graph {:title (t :graph) :icon "hierarchy"}
      :all-files {:title (t :all-files) :icon "files"}
      :file {:title (some-> (:path path-params) (string/split #"/") last) :icon "file"}
      :settings {:title (t :settings) :icon "settings"}
      (:notes :note-new) {:title (t :notes/title) :icon "notes"}
      :planner {:title (t :planner/title) :icon "calendar-event"}
      :tasks {:title (t :tasks/title) :icon "checkbox"}
      {:title (route-handler/get-title to path-params) :icon "file"})))

(defn- tab-menu
  [{:keys [id pinned?]} tab-count]
  (let [item (fn [k label f & [shortcut]]
               (ui/menu-link {:key k
                              :on-click (fn [_]
                                          (state/hide-custom-context-menu!)
                                          (f))
                              :shortcut shortcut}
                             label))]
    [:.menu-links-wrapper
     (item "new" (t :tab-bar/new-tab) tabs-handler/new-tab!
           (ui/keyboard-shortcut-from-config :tabs/new))
     (item "duplicate" (t :tab-bar/duplicate) #(tabs-handler/duplicate-tab! id))
     (item "pin" (t (if pinned? :tab-bar/unpin :tab-bar/pin)) #(tabs-handler/toggle-pin! id))
     [:hr.menu-separator]
     (when (> tab-count 1)
       (item "close" (t :tab-bar/close) #(tabs-handler/close-tab! id)
             (ui/keyboard-shortcut-from-config :tabs/close)))
     (when (> tab-count 1)
       (item "close-others" (t :tab-bar/close-others) #(tabs-handler/close-other-tabs! id)))
     (when (> tab-count 1)
       (item "close-right" (t :tab-bar/close-right) #(tabs-handler/close-tabs-to-right! id)))
     (when (tabs-handler/has-closed-tabs?)
       (item "reopen" (t :tab-bar/reopen-closed) tabs-handler/reopen-closed-tab!
             (ui/keyboard-shortcut-from-config :tabs/reopen-closed)))]))

(defn- drop-side
  "Which half of the tab element the pointer is over."
  [e]
  (let [rect (.getBoundingClientRect (.-currentTarget e))]
    (if (< (- (.-clientX e) (.-left rect)) (/ (.-width rect) 2)) :before :after)))

(defn- dragging-tab? [e]
  (some #(= tab-mime %) (array-seq (.. e -dataTransfer -types))))

(defn- dragging-page? [e]
  (some #(= "page-name" %) (array-seq (.. e -dataTransfer -types))))

(rum/defc tab-item
  [{:keys [id route pinned?] :as tab} index {:keys [active? tab-count drop-target set-drop-target!]}]
  (let [{:keys [title icon extension? emoji]} (tab-info route)
        title (if (string/blank? title) (t :untitled) title)
        drop-side' (when (= id (:id drop-target)) (:side drop-target))]
    [:div.ls-tab
     {:class (util/classnames [{:is-active active?
                                :is-pinned pinned?
                                :drop-before (= :before drop-side')
                                :drop-after (= :after drop-side')}])
      :title title
      :role "tab"
      :aria-selected (str (boolean active?))
      :data-tab-id id
      :draggable true
      :on-drag-start (fn [e]
                       (.setData (.-dataTransfer e) tab-mime id)
                       (set! (.. e -dataTransfer -effectAllowed) "move"))
      :on-drag-over (fn [e]
                      (when (or (dragging-tab? e) (dragging-page? e))
                        (.preventDefault e)
                        (let [side (drop-side e)]
                          (when-not (= drop-target {:id id :side side})
                            (set-drop-target! {:id id :side side})))))
      :on-drag-leave (fn [_] (set-drop-target! nil))
      :on-drop (fn [e]
                 (.preventDefault e)
                 (.stopPropagation e)
                 (set-drop-target! nil)
                 (let [dt (.-dataTransfer e)
                       dragged (.getData dt tab-mime)
                       page (.getData dt "page-name")
                       to (if (= :after (drop-side e)) (inc index) index)]
                   (cond
                     (not (string/blank? dragged))
                     (tabs-handler/move-tab! dragged to)

                     (not (string/blank? page))
                     (tabs-handler/open-page-in-new-tab! page :activate? true))))
      :on-mouse-down (fn [e]
                       ;; no autoscroll cursor on middle click
                       (when (= 1 (.-button e)) (.preventDefault e)))
      :on-mouse-up (fn [e]
                     (when (= 1 (.-button e))
                       (.preventDefault e)
                       (tabs-handler/close-tab! id)))
      :on-click (fn [e]
                  (when (zero? (.-button e))
                    (tabs-handler/switch-to! id)))
      :on-double-click (fn [e]
                         (util/stop e)
                         (tabs-handler/toggle-pin! id))
      :on-context-menu (fn [e]
                         (common-handler/show-custom-context-menu! e (tab-menu tab tab-count)))}
     [:span.ls-tab-icon
      (if emoji
        [:span.ls-tab-emoji emoji]
        (ui/icon icon {:size 14 :extension? extension?}))]
     (when-not pinned?
       [:span.ls-tab-title title])
     (when (and (not pinned?) (> tab-count 1))
       [:button.ls-tab-close
        {:title (t :tab-bar/close)
         :tab-index -1
         :on-click (fn [e]
                     (util/stop e)
                     (tabs-handler/close-tab! id))}
        (ui/icon "x" {:size 12})])]))

(rum/defc tab-bar-inner
  [{:keys [tabs active]}]
  (let [[drop-target set-drop-target!] (rum/use-state nil)
        *scroller (rum/use-ref nil)
        tab-count (count tabs)]
    ;; keep the active tab in view
    (rum/use-effect!
     (fn []
       (when-let [el (some-> (rum/deref *scroller)
                             (.querySelector (str "[data-tab-id=\"" active "\"]")))]
         (.scrollIntoView el #js {:block "nearest" :inline "nearest"})))
     [active tab-count])
    [:div.ls-tab-bar
     {:role "tablist"
      :on-drag-over (fn [e]
                      (when (dragging-page? e) (.preventDefault e)))
      :on-drop (fn [e]
                 ;; a page dropped on the empty part of the bar
                 (let [page (.getData (.-dataTransfer e) "page-name")]
                   (when-not (string/blank? page)
                     (.preventDefault e)
                     (tabs-handler/open-page-in-new-tab! page :activate? true))))
      :on-double-click (fn [e]
                         ;; double click on the empty strip, like a browser
                         (when-not (.closest (.-target e) ".ls-tab, .ls-tab-new")
                           (tabs-handler/new-tab!)))}
     [:div.ls-tab-scroller
      {:ref *scroller
       :on-wheel (fn [e]
                   (let [el (.-currentTarget e)]
                     (when (zero? (.-deltaX e))
                       (set! (.-scrollLeft el) (+ (.-scrollLeft el) (.-deltaY e))))))}
      (for [[i tab] (map-indexed vector tabs)]
        (rum/with-key
          (tab-item tab i {:active? (= active (:id tab))
                           :tab-count tab-count
                           :drop-target drop-target
                           :set-drop-target! set-drop-target!})
          (:id tab)))]
     (ui/with-shortcut :tabs/new "bottom"
       [:button.ls-tab-new
        {:title (t :tab-bar/new-tab)
         :on-click (fn [e]
                     (util/stop e)
                     (tabs-handler/new-tab!))}
        (ui/icon "plus" {:size 14})])]))

(rum/defc tab-bar < rum/reactive
  []
  (let [st (rum/react tabs-handler/*tabs)
        _ (state/sub :route-match)
        _ (state/sub :ui/tabs?)
        repo (state/sub :git/current-repo)]
    (when (and (tabs-handler/enabled?)
               repo
               (= repo (:repo st))
               (seq (:tabs st)))
      (tab-bar-inner st))))
