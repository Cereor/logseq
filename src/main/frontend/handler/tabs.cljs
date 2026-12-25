(ns frontend.handler.tabs
  "Native tabs. Every tab is an app route (page, zoomed block, whiteboard,
  journals, all pages...) with its own back/forward history, saved per graph in
  local storage. The pure transitions live in frontend.util.tabs.

  The router reports every route change here. A change this namespace asked for
  (switching tabs, stepping a tab's history) only updates the active tab; any
  other change is a visit in the active tab."
  (:require [clojure.string :as string]
            [frontend.config :as config]
            [frontend.db.model :as model]
            [frontend.handler.route :as route-handler]
            [frontend.mobile.util :as mobile-util]
            [frontend.state :as state]
            [frontend.storage :as storage]
            [frontend.util :as util]
            [frontend.util.tabs :as tabs]))

(defonce ^{:doc "Tab state, see frontend.util.tabs, plus the :repo it belongs to."}
  *tabs
  (atom nil))

(defonce ^:private *pending
  ;; The route a tab switch or history step is on its way to.
  (atom nil))

(defn enabled?
  []
  (and (state/tabs-enabled?)
       (not config/publishing?)
       (not (util/mobile?))
       (not (mobile-util/native-platform?))))

(defn- storage-key [repo] (str "ls-tabs/" repo))

(defn- new-id [] (str (random-uuid)))

(defn- current-route []
  (tabs/route (state/get-route-match)))

(defn ready?
  "Is there tab state for the current graph?"
  []
  (let [repo (:repo @*tabs)]
    (and (enabled?) (some? repo) (= repo (state/get-current-repo)))))

(defn- load-saved [repo]
  (try
    (tabs/<-storage (storage/get (storage-key repo)))
    (catch :default e
      (js/console.warn "Ignoring unreadable saved tabs" e)
      nil)))

(defonce persist-watch
  (add-watch *tabs ::persist
             (fn [_ _ old new]
               (when-let [repo (:repo new)]
                 (when (not= old new)
                   (storage/set (storage-key repo) (tabs/->storage new)))))))

(defn- go-to-route!
  "Show route `r` without recording a visit."
  [r]
  (when (and r (not (tabs/same-route? (current-route) r)))
    (reset! *pending r)
    (when (= :whiteboard (:to r))
      (state/set-onboarding-whiteboard! true))
    (route-handler/redirect! (assoc r :push false))))

(defn- adopt!
  "Take over the saved tabs of `repo` without navigating away from `r`: the tab
  already showing `r` becomes active, or a new one is opened for it."
  [repo r]
  (let [saved (or (load-saved repo) {:tabs [] :closed []})
        existing (some #(when (tabs/same-route? (:route %) r) %) (:tabs saved))
        st (if existing
             (tabs/activate saved (:id existing))
             (tabs/add-tab saved (tabs/new-tab (new-id) r)
                           {:activate? true :after (:active saved)}))]
    (reset! *tabs (assoc st :repo repo))))

(defn ensure-state!
  "Make sure the current graph has tab state, adopting the current route."
  []
  (let [repo (state/get-current-repo)]
    (when (and (enabled?) repo (not= repo (:repo @*tabs)))
      (adopt! repo (or (current-route) {:to :home})))))

(defn restore!
  "Called once a graph is ready: bring back its saved tabs. At startup or after
  a graph switch the app sits on the journals, so the saved active tab is shown
  instead; if the user already went elsewhere, that route is kept."
  [repo]
  (when (and (enabled?) repo (not= repo (:repo @*tabs)))
    (let [r (or (current-route) {:to :home})
          saved (load-saved repo)]
      (if (and saved (= :home (:to r)))
        (do
          (reset! *tabs (assoc saved :repo repo))
          (go-to-route! (:route (tabs/active-tab saved))))
        (adopt! repo r)))))

(defn on-route-changed!
  "Router hook, called after every route change."
  [match]
  (when (enabled?)
    (when-let [r (tabs/route match)]
      (let [repo (state/get-current-repo)
            pending @*pending]
        (reset! *pending nil)
        (cond
          (nil? repo)
          nil

          ;; Before the graph is ready the app passes through the journals;
          ;; restore! takes over then. A real visit adopts right away.
          (not= repo (:repo @*tabs))
          (when-not (= :home (:to r))
            (adopt! repo r))

          (and pending (tabs/same-route? pending r))
          (swap! *tabs tabs/set-active-route r)

          :else
          (swap! *tabs tabs/visit r (new-id)))))))

;;; History

(defn- step!
  [direction]
  (if (ready?)
    (when-let [[st r] ((if (= :back direction) tabs/back tabs/forward) @*tabs)]
      (reset! *tabs st)
      (go-to-route! r))
    (if (= :back direction)
      (js/window.history.back)
      (js/window.history.forward))))

(reset! route-handler/*history-handler step!)

(defn can-go?
  [direction]
  (if (ready?)
    (seq (get (tabs/active-tab @*tabs) (if (= :back direction) :back :forward)))
    true))

;;; Tab actions

(defn switch-to!
  [id]
  (when (ready?)
    (when-let [tab (tabs/tab-by-id @*tabs id)]
      (swap! *tabs tabs/activate id)
      (go-to-route! (:route tab)))))

(defn page-route
  "Route showing page or whiteboard `page-name`, or the block with uuid. The
  name keeps its case: routes compare case-insensitively, and a page that does
  not exist yet is created with the name as given."
  [page-name-or-uuid]
  (let [s (string/trim (str page-name-or-uuid))]
    (cond
      (and (string? page-name-or-uuid) (model/whiteboard-page? s))
      {:to :whiteboard :path-params {:name (util/page-name-sanity-lc s)}}

      :else
      {:to :page :path-params {:name s}})))

(defn open-in-new-tab!
  "Open route `r` in a new tab, in the background unless `activate?`. Without
  tabs it is an ordinary visit."
  [r & {:keys [activate?]}]
  (ensure-state!)
  (if (ready?)
    (let [r (tabs/route r)
          active (:active @*tabs)]
      (swap! *tabs tabs/add-tab
             (tabs/new-tab (new-id) r :opener (when-not activate? active))
             {:activate? activate? :after active})
      (when activate? (go-to-route! r)))
    (route-handler/redirect! r)))

(defn open-page-in-new-tab!
  [page-name-or-uuid & {:keys [activate?]}]
  (open-in-new-tab! (page-route page-name-or-uuid) :activate? activate?))

(defn new-tab!
  "A new tab on the journals, with search open to pick where it goes."
  []
  (ensure-state!)
  (when (ready?)
    (swap! *tabs tabs/add-tab (tabs/new-tab (new-id) {:to :home}) {:activate? true})
    (go-to-route! {:to :home})
    (state/pub-event! [:go/search])))

(defn duplicate-tab!
  [id]
  (when-let [tab (and (ready?) (tabs/tab-by-id @*tabs id))]
    (swap! *tabs tabs/add-tab
           (assoc (tabs/new-tab (new-id) (:route tab))
                  :back (:back tab) :forward (:forward tab))
           {:activate? true :after id})))

(defn close-tab!
  "Close tab `id`. The last tab is not closed: it goes back to the journals."
  [id]
  (when (ready?)
    (let [st @*tabs]
      (if (<= (count (:tabs st)) 1)
        (when-not (= :home (:to (:route (tabs/active-tab st))))
          (swap! *tabs tabs/navigate {:to :home})
          (go-to-route! {:to :home}))
        (let [st' (tabs/close-tab st id)]
          (reset! *tabs st')
          (when (not= (:active st) (:active st'))
            (go-to-route! (:route (tabs/active-tab st')))))))))

(defn close-current-tab!
  []
  (when (ready?)
    (close-tab! (:active @*tabs))))

(defn- apply-and-show!
  "Apply a transition; if it changed the active tab, show the new one."
  [f & args]
  (when (ready?)
    (let [before (:active @*tabs)
          st (apply swap! *tabs f args)]
      (when (not= before (:active st))
        (go-to-route! (:route (tabs/active-tab st)))))))

(defn close-other-tabs! [id] (apply-and-show! tabs/close-others id))

(defn close-tabs-to-right! [id] (apply-and-show! tabs/close-to-right id))

(defn reopen-closed-tab!
  []
  (when (ready?)
    (when-let [st (tabs/reopen-closed @*tabs (new-id))]
      (reset! *tabs st)
      (go-to-route! (:route (tabs/active-tab st))))))

(defn has-closed-tabs?
  []
  (and (ready?) (seq (:closed @*tabs))))

(defn toggle-pin!
  [id]
  (when (ready?)
    (swap! *tabs tabs/toggle-pin id)))

(defn toggle-pin-current!
  []
  (when (ready?)
    (toggle-pin! (:active @*tabs))))

(defn move-tab!
  [id to-index]
  (when (ready?)
    (swap! *tabs tabs/move-tab id to-index)))

(defn select-relative!
  [offset]
  (when (ready?)
    (some-> (tabs/cycle-id @*tabs offset) switch-to!)))

(defn select-nth!
  [n]
  (when (ready?)
    (some-> (tabs/nth-id @*tabs n) switch-to!)))

;;; Pages renamed or deleted

(defn page-renamed!
  "Must run before the rename redirects, so a pinned tab on the page follows
  the new name instead of spawning a new tab."
  [old-name new-name]
  (when (ready?)
    (swap! *tabs tabs/rename-page old-name new-name)))

(defn page-deleted!
  [page-name]
  (when (ready?)
    (swap! *tabs tabs/drop-page page-name)))

(defn new-tab-click?
  "Should this click on a link open it in a new tab? Ctrl/Cmd+click or a
  middle click, when tabs are on."
  [e]
  (and (enabled?)
       (or (util/meta-key? e)
           (= 1 (.-button e)))))

(defn toggle-enabled!
  []
  (state/toggle-tabs!)
  (when (enabled?)
    (ensure-state!)))
