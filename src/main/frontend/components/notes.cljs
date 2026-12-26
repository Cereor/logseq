(ns frontend.components.notes
  "The notes wall (a tile per page) and the quick note composer."
  (:require [clojure.string :as string]
            [frontend.config :as config]
            [frontend.context.i18n :refer [t]]
            [frontend.db-mixins :as db-mixins]
            [frontend.handler.notes :as notes-handler]
            [frontend.handler.route :as route-handler]
            [frontend.mobile.util :as mobile-util]
            [frontend.state :as state]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [frontend.util.notes :as notes]
            [goog.functions :refer [debounce]]
            [rum.core :as rum]))

(def ^:private page-size 40)
(def ^:private preview-lines 5)

(defn format-date
  "A date in the app's language, with the year only when it isn't this one."
  [ms]
  (let [d (js/Date. ms)
        lang (some-> (state/sub :preferred-language) name)
        opts (cond-> {:month "long" :day "numeric"}
               (not= (.getFullYear d) (.getFullYear (js/Date.))) (assoc :year "numeric"))]
    (try
      (.toLocaleDateString d (or lang js/undefined) (clj->js opts))
      (catch :default _
        (.toLocaleDateString d js/undefined (clj->js opts))))))

(defn- confirm-delete! [note]
  (state/set-modal!
   (ui/make-confirm-modal
    {:title (t :notes/delete-confirm (:title note))
     :on-confirm (fn [_e {:keys [close-fn]}]
                   (close-fn)
                   (notes-handler/delete! note))})))

(rum/defc tile-actions
  [note close!]
  (let [action (fn [icon label f]
                 [:button.ls-note-action
                  {:title label
                   :aria-label label
                   :on-click (fn [e]
                               (util/stop e)
                               (close!)
                               (f note))}
                  (ui/icon icon {:size 18})])]
    [:div.ls-note-actions
     (action (if (:pinned? note) "pinned-off" "pin")
             (t (if (:pinned? note) :notes/unpin :notes/pin)) notes-handler/toggle-pin!)
     (action (if (:archived? note) "archive-off" "archive")
             (t (if (:archived? note) :notes/unarchive :notes/archive)) notes-handler/toggle-archive!)
     (action "note-off" (t :notes/remove) notes-handler/remove-from-notes!)
     (action "trash" (t :notes/delete) confirm-delete!)]))

(rum/defc tile-body < rum/static
  ;; `time` is only here to render again after an edit
  [note-id _time]
  (let [text (notes-handler/preview note-id preview-lines)]
    [:div.ls-note-preview
     (if (string/blank? text) (t :notes/no-text) text)]))

(rum/defcs tile <
  (rum/local false ::menu?)
  [state {:keys [id title time pinned? note?] :as note}]
  (let [*menu? (::menu? state)]
    [:div.ls-note-tile
     {:role "button"
      :tab-index 0
      :on-click #(notes-handler/open! note)
      :on-key-down #(when (= "Enter" (.-key %)) (notes-handler/open! note))}
     [:div.ls-note-title
      [:span.flex-1 title]
      (when pinned? (ui/icon "pin" {:size 14 :class "ls-note-pin"}))]
     (tile-body id time)
     [:div.ls-note-footer
      [:span.flex-1 (format-date time)]
      (if note?
        [:button.ls-note-more
         {:title (t :notes/more)
          :aria-label (t :notes/more)
          :on-click (fn [e]
                      (util/stop e)
                      (swap! *menu? not))}
         (ui/icon (if @*menu? "x" "dots") {:size 18})]
        [:button.ls-note-add
         {:on-click (fn [e]
                      (util/stop e)
                      (notes-handler/add-to-notes! note))}
         (ui/icon "plus" {:size 16}) [:span (t :notes/add)]])]
     (when @*menu?
       (tile-actions note #(reset! *menu? false)))]))

(defn- column-count []
  (let [width (or (some-> (js/document.getElementById "main-content-container") .-clientWidth)
                  js/window.innerWidth)]
    (max 2 (min 4 (quot width 300)))))

(rum/defc tile-grid
  [notes]
  (let [[n set-n!] (rum/use-state (column-count))]
    (rum/use-effect!
     (fn []
       (let [on-resize (debounce #(set-n! (column-count)) 100)]
         (on-resize)
         (.addEventListener js/window "resize" on-resize)
         #(.removeEventListener js/window "resize" on-resize)))
     [])
    [:div.ls-note-grid
     (for [[i column] (map-indexed vector (notes/columns n notes))]
       [:div.ls-note-column {:key i}
        (for [note column]
          (rum/with-key (tile note) (:id note)))])]))

(defn- notes-for [{:keys [notes others]} view]
  (case view
    :archive (filter :archived? notes)
    :others others
    (remove :archived? notes)))

(defn- onboarding?
  "On a phone without a graph the home page shows how to add one."
  []
  (and (mobile-util/native-platform?)
       (or (nil? (state/get-current-repo)) (config/demo-graph?))))

(rum/defcs notes-view < rum/reactive
  (db-mixins/graph-query ::notes notes-handler/load-notes)
  (rum/local :notes ::view)
  (rum/local page-size ::shown)
  {:did-mount (fn [state]
                (if (onboarding?)
                  (route-handler/redirect-to-home!)
                  ;; a draft left behind by a killed app
                  (notes-handler/commit-draft!))
                state)}
  [state _repo]
  (let [*view (::view state)
        *shown (::shown state)
        all @(::notes state)
        notes (notes-for all @*view)
        shown (take @*shown notes)
        show! (fn [view]
                (reset! *shown page-size)
                (reset! *view view))]
    [:div.ls-notes
     [:div.ls-notes-header
      [:h1.title (t :notes/title)]
      (when-not (state/mobile?)
        [:button.ls-notes-new
         {:on-click #(route-handler/redirect! {:to :note-new})}
         (ui/icon "plus" {:size 18}) [:span (t :notes/new)]])]
     [:button.ls-notes-search
      {:on-click #(state/pub-event! [:go/search])}
      (ui/icon "search" {:size 20})
      [:span (t :notes/search)]]
     [:div.ls-notes-filters
      (for [[view label] [[:notes (t :notes/title)]
                          [:archive (t :notes/archived)]
                          [:others (t :notes/other-pages)]]]
        [:button.ls-chip
         {:key view
          :class (when (= view @*view) "active")
          :on-click #(show! view)}
         label])]
     (when (= :others @*view)
       [:p.ls-notes-hint (t :notes/other-pages-hint)])
     (if (seq shown)
       (ui/infinite-list
        "main-content-container"
        (tile-grid shown)
        {:has-more (> (count notes) @*shown)
         :more (t :notes/show-more)
         :on-load #(swap! *shown + page-size)})
       [:div.ls-notes-empty
        [:p (t (case @*view
                 :archive :notes/empty-archive
                 :others :notes/empty-others
                 :notes/empty))]
        (when (and (= :notes @*view) (seq (:others all)))
          [:button.ls-chip {:on-click #(show! :others)} (t :notes/choose)])])]))

(rum/defc notes-page < rum/reactive
  []
  (when-let [repo (state/sub :git/current-repo)]
    (rum/with-key (notes-view repo) repo)))

(rum/defcs composer <
  {:init (fn [state]
           (let [{:keys [title body]} (notes-handler/load-draft)]
             (assoc state ::title (atom title) ::body (atom body) ::discard? (atom false))))
   :will-unmount (fn [state]
                   (if @(::discard? state)
                     (notes-handler/discard-draft!)
                     (notes-handler/commit-draft!))
                   state)}
  "Leaving this page in any way saves the note."
  [state]
  (let [*title (::title state)
        *body (::body state)
        changed! #(notes-handler/save-draft! {:title @*title :body @*body})
        leave! #(route-handler/redirect! {:to :notes})]
    [:div.ls-composer
     ;; the global "enter opens the selected block" shortcut would eat line breaks
     {:on-key-down util/stop-propagation}
     [:div.ls-composer-bar
      [:button {:on-click (fn [] (reset! (::discard? state) true) (leave!))}
       (ui/icon "trash" {:size 18}) [:span (t :notes/discard)]]
      [:button.primary {:on-click leave!}
       (ui/icon "check" {:size 18}) [:span (t :notes/save)]]]
     [:input.ls-composer-title
      {:placeholder (t :notes/title-placeholder)
       :default-value @*title
       :on-change (fn [e] (reset! *title (util/evalue e)) (changed!))
       :on-key-down (fn [e]
                      (when (and (= "Enter" (.-key e)) (not (util/goog-event-is-composing? e true)))
                        (util/stop e)
                        (.focus (js/document.querySelector ".ls-composer-body"))))}]
     [:textarea.ls-composer-body
      {:auto-focus true
       :placeholder (t :notes/body-placeholder)
       :default-value @*body
       :on-change (fn [e] (reset! *body (util/evalue e)) (changed!))}]]))
