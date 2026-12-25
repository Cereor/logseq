(ns frontend.util.tabs
  "Pure state transitions for native tabs.

  A tab holds a route (any app route: page, zoomed block, whiteboard, journals,
  all pages...) plus its own back/forward stacks, so every tab browses on its
  own the way browser tabs do. The state is

    {:tabs   [{:id :route :pinned? :back [routes] :forward [routes]} ...]
     :active id
     :closed [{:route :pinned?} ...]}   ; most recent last

  Pinned tabs always stay in front of unpinned ones."
  (:require [clojure.string :as string]))

(def max-history 50)
(def max-closed 20)

(def ^:private transient-query-params
  "Query params that act once on arrival (scroll to an anchor, focus a
  whiteboard shape) and must not fire again whenever the tab is revisited."
  [:anchor :block-id])

(def ^:private page-routes #{:page :page-block :whiteboard})

(defn route
  "Normalize a reitit match, or a route map, into the route a tab stores."
  [m]
  (when-let [to (or (:to m) (get-in m [:data :name]))]
    (let [path-params (not-empty (:path-params m))
          query-params (not-empty (apply dissoc (:query-params m) transient-query-params))]
      (cond-> {:to to}
        path-params (assoc :path-params path-params)
        query-params (assoc :query-params query-params)))))

(defn- route-key
  [{:keys [to path-params]}]
  [to (if (string? (:name path-params))
        (update path-params :name string/lower-case)
        path-params)])

(defn same-route?
  "Do two routes show the same thing? Page names compare case-insensitively and
  query params are ignored."
  [a b]
  (boolean (and a b (= (route-key a) (route-key b)))))

(defn route-page-name
  "Lower-cased page (or whiteboard) name a route shows, if any."
  [r]
  (when (contains? page-routes (:to r))
    (some-> (get-in r [:path-params :name]) string/lower-case)))

;;; Lookup

(defn tab-index [state id]
  (first (keep-indexed (fn [i tab] (when (= id (:id tab)) i)) (:tabs state))))

(defn tab-by-id [state id]
  (some #(when (= id (:id %)) %) (:tabs state)))

(defn active-tab [state]
  (tab-by-id state (:active state)))

(defn- push-capped [v x cap]
  (vec (take-last cap (conj (vec v) x))))

(defn- update-tab [state id f & args]
  (if-let [i (tab-index state id)]
    (apply update-in state [:tabs i] f args)
    state))

(defn- pinned-count [tabs]
  (count (filter :pinned? tabs)))

(defn- insert-at [v i x]
  (let [v (vec v)
        i (max 0 (min i (count v)))]
    (vec (concat (subvec v 0 i) [x] (subvec v i)))))

(defn- remove-at [v i]
  (let [v (vec v)]
    (vec (concat (subvec v 0 i) (subvec v (inc i))))))

;;; Transitions

(defn new-tab
  [id r & {:keys [pinned? opener]}]
  (cond-> {:id id :route r :pinned? (boolean pinned?) :back [] :forward []}
    opener (assoc :opener opener)))

(defn initial
  "A fresh state holding a single tab on route `r`."
  [id r]
  {:tabs [(new-tab id r)] :active id :closed []})

(defn activate [state id]
  (if (tab-by-id state id)
    (assoc state :active id)
    state))

(defn add-tab
  "Add `tab`. A tab opened from another one (:opener) goes after that tab and
  any tabs it already opened, like background tabs in a browser; otherwise it
  goes after :after, or last. Unpinned tabs never land inside the pinned group."
  [state tab {:keys [activate? after]}]
  (let [tabs (:tabs state)
        opener (:opener tab)
        anchor-i (cond
                   opener
                   (when-let [i (tab-index state opener)]
                     (loop [j i]
                       (if (= opener (:opener (get tabs (inc j))))
                         (recur (inc j))
                         j)))

                   after (tab-index state after)
                   :else nil)
        i (if anchor-i (inc anchor-i) (count tabs))
        pc (pinned-count tabs)
        i (if (:pinned? tab) (min i pc) (max i pc))
        state (assoc state :tabs (insert-at tabs i tab))]
    (if (or activate? (nil? (active-tab state)))
      (assoc state :active (:id tab))
      state)))

(defn navigate
  "Record that the active tab went to route `r`: the old route goes onto its back
  stack and the forward stack is dropped."
  [state r]
  (if-let [tab (active-tab state)]
    (update-tab state (:id tab)
                (fn [t]
                  (if (same-route? (:route t) r)
                    (assoc t :route r)
                    (-> t
                        (update :back push-capped (:route t) max-history)
                        (assoc :forward [] :route r)))))
    state))

(defn visit
  "The user went to `r` in the active tab. A pinned tab stays on its route, so a
  visit away from it opens tab `new-id` instead."
  [state r new-id]
  (let [tab (active-tab state)]
    (if (and (:pinned? tab) (not (same-route? (:route tab) r)))
      (add-tab state (new-tab new-id r) {:activate? true :after (:id tab)})
      (navigate state r))))

(defn set-active-route
  "Update the active tab's route in place, e.g. new query params from a
  navigation the tab state itself asked for."
  [state r]
  (if-let [tab (active-tab state)]
    (update-tab state (:id tab) assoc :route r)
    state))

(defn back
  "[state route] after stepping the active tab back, or nil."
  [state]
  (let [tab (active-tab state)]
    (when-let [r (peek (:back tab))]
      [(update-tab state (:id tab)
                   (fn [t]
                     (-> t
                         (update :back pop)
                         (update :forward push-capped (:route t) max-history)
                         (assoc :route r))))
       r])))

(defn forward
  "[state route] after stepping the active tab forward, or nil."
  [state]
  (let [tab (active-tab state)]
    (when-let [r (peek (:forward tab))]
      [(update-tab state (:id tab)
                   (fn [t]
                     (-> t
                         (update :forward pop)
                         (update :back push-capped (:route t) max-history)
                         (assoc :route r))))
       r])))

(defn- remember-closed [state tab]
  (update state :closed push-capped (select-keys tab [:route :pinned?]) max-closed))

(defn close-tab
  "Close tab `id`. Closing the active tab activates its right neighbour, or the
  left one at the end. The last tab cannot be closed."
  [state id]
  (let [tabs (:tabs state)
        i (tab-index state id)]
    (if (or (nil? i) (<= (count tabs) 1))
      state
      (let [tabs' (remove-at tabs i)
            active (if (= id (:active state))
                     (:id (or (get tabs' i) (get tabs' (dec i))))
                     (:active state))]
        (-> state
            (remember-closed (nth tabs i))
            (assoc :tabs tabs' :active active))))))

(defn- close-where
  "Close every unpinned tab for which (pred index tab) is true, keeping `keep-id`."
  [state keep-id pred]
  (let [closing (keep-indexed (fn [i tab]
                                (when (and (not (:pinned? tab))
                                           (not= keep-id (:id tab))
                                           (pred i tab))
                                  tab))
                              (:tabs state))
        ids (set (map :id closing))
        state (reduce remember-closed state closing)
        state (update state :tabs #(vec (remove (comp ids :id) %)))]
    (if (contains? ids (:active state))
      (assoc state :active keep-id)
      state)))

(defn close-others
  "Close all unpinned tabs except `id`."
  [state id]
  (close-where state id (constantly true)))

(defn close-to-right
  "Close the unpinned tabs right of `id`."
  [state id]
  (if-let [i (tab-index state id)]
    (close-where state id (fn [j _] (> j i)))
    state))

(defn reopen-closed
  "Reopen the most recently closed tab as `new-id`, right after the active tab."
  [state new-id]
  (when-let [{:keys [route pinned?]} (peek (:closed state))]
    (-> state
        (update :closed pop)
        (add-tab (new-tab new-id route :pinned? pinned?)
                 {:activate? true :after (:active state)}))))

(defn toggle-pin
  "Pin or unpin tab `id`. It moves to the end of the pinned group either way."
  [state id]
  (if-let [i (tab-index state id)]
    (let [tabs (:tabs state)
          tab (update (nth tabs i) :pinned? not)
          tabs' (remove-at tabs i)
          pc (pinned-count tabs')]
      (assoc state :tabs (insert-at tabs' pc tab)))
    state))

(defn move-tab
  "Move tab `id` to index `to` (counted in the list before the move), kept
  inside its own pinned or unpinned group."
  [state id to]
  (if-let [i (tab-index state id)]
    (let [tabs (:tabs state)
          tab (nth tabs i)
          to (if (> to i) (dec to) to)
          tabs' (remove-at tabs i)
          pc (pinned-count tabs')
          to (if (:pinned? tab) (min to pc) (max to pc))]
      (assoc state :tabs (insert-at tabs' to tab)))
    state))

(defn cycle-id
  "Id of the tab `offset` places from the active one, wrapping around."
  [state offset]
  (let [tabs (:tabs state)
        n (count tabs)]
    (when (pos? n)
      (let [i (or (tab-index state (:active state)) 0)]
        (:id (nth tabs (mod (+ i offset) n)))))))

(defn nth-id
  "Id of the tab at 1-based `n`; 9 always means the last tab, like browsers."
  [state n]
  (let [tabs (:tabs state)]
    (cond
      (empty? tabs) nil
      (= n 9) (:id (peek tabs))
      :else (:id (get tabs (dec n))))))

;;; Pages renamed or deleted elsewhere

(defn- map-routes
  "Apply f to every route the state holds: tabs, their histories, closed tabs."
  [state f]
  (-> state
      (update :tabs (fn [tabs]
                      (mapv (fn [tab]
                              (-> tab
                                  (update :route f)
                                  (update :back #(mapv f %))
                                  (update :forward #(mapv f %))))
                            tabs)))
      (update :closed (fn [closed] (mapv #(update % :route f) closed)))))

(defn rename-page
  "Point routes on page `old-name` at `new-name`."
  [state old-name new-name]
  (let [old-name (string/lower-case (str old-name))]
    (map-routes state (fn [r]
                        (if (= old-name (route-page-name r))
                          (assoc-in r [:path-params :name] new-name)
                          r)))))

(defn drop-page
  "Forget deleted page `page-name`: close inactive tabs on it and drop it from
  every history."
  [state page-name]
  (let [page-name (string/lower-case (str page-name))
        on-page? #(= page-name (route-page-name %))
        active-id (:active state)
        tabs (vec (remove #(and (on-page? (:route %)) (not= active-id (:id %))) (:tabs state)))
        prune #(vec (remove on-page? %))]
    (-> state
        (assoc :tabs (mapv #(-> % (update :back prune) (update :forward prune)) tabs))
        (update :closed (fn [closed] (vec (remove (comp on-page? :route) closed)))))))

;;; Storage

(defn ->storage
  "The part of the state worth keeping across restarts."
  [state]
  {:tabs (mapv #(select-keys % [:id :route :pinned? :back :forward]) (:tabs state))
   :active (:active state)
   :closed (vec (:closed state))})

(defn- valid-route? [r]
  (and (map? r) (keyword? (:to r))))

(defn <-storage
  "Rebuild a state from storage, dropping anything malformed. Nil when nothing
  usable is left."
  [data]
  (when (map? data)
    (let [routes #(vec (filter valid-route? %))
          tabs (->> (:tabs data)
                    (filter #(and (map? %) (string? (:id %)) (valid-route? (:route %))))
                    (map (fn [tab]
                           (-> (select-keys tab [:id :route :pinned? :back :forward])
                               (update :pinned? boolean)
                               (update :back routes)
                               (update :forward routes))))
                    (sort-by (comp not :pinned?))
                    (vec))]
      (when (seq tabs)
        {:tabs tabs
         :active (if (some #(= (:active data) (:id %)) tabs)
                   (:active data)
                   (:id (first tabs)))
         :closed (->> (:closed data)
                      (filter #(valid-route? (:route %)))
                      (take-last max-closed)
                      (vec))}))))
