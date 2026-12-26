(ns frontend.handler.outline
  "Data and navigation behind the page outline in the right sidebar."
  (:require [datascript.core :as d]
            [frontend.db :as db]
            [frontend.db.model :as model]
            [frontend.db.react :as react]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.route :as route-handler]
            [frontend.state :as state]
            [frontend.util :as util]
            [frontend.util.outline :as outline]))

(defn- sorted-children
  [e]
  (when-let [children (seq (:block/_parent e))]
    (model/sort-by-left children e {:check? false})))

(defn page-nodes
  "All blocks of a page in document order, as input for frontend.util.outline."
  [page-entity]
  ;; the stack is a vector: peek/pop work on its end, so children go in reversed
  (loop [stack (into [] (map #(vector % 1 #{})) (reverse (sorted-children page-entity)))
         result (transient [])]
    (if-let [[e depth ancestors] (peek stack)]
      (let [children (sorted-children e)
            ancestors' (conj ancestors (:db/id e))
            stack (into (pop stack)
                        (map #(vector % (inc depth) ancestors') (reverse children)))]
        (recur stack
               (if (:block/pre-block? e)
                 result
                 (conj! result {:id (:db/id e)
                                :uuid (:block/uuid e)
                                :depth depth
                                :ancestor-ids ancestors
                                :has-children? (boolean (seq children))
                                :heading (or (get-in e [:block/properties :heading])
                                             (and (or (= 1 depth) (seq children))
                                                  (outline/bold-heading? (:block/content e))))
                                :content (:block/content e)}))))
      (persistent! result))))

(defn build
  "Outline of the page with db id `page-id`."
  [page-id]
  (when-let [page (db/entity page-id)]
    (outline/build (page-nodes page))))

(def ^:private watched-attrs
  #{:block/content :block/properties :block/parent :block/left :block/page})

(defn- page-of [db e]
  (some-> (d/entity db e) :block/page :db/id))

(defn touches-page?
  "Does a transaction change the blocks of page `page-id`?"
  [{:keys [tx-data db-before db-after]} page-id]
  (some (fn [datom]
          (let [a (:a datom)]
            (or (and (= :block/page a) (= page-id (:v datom)))
                (and (contains? watched-attrs a)
                     (or (= page-id (page-of db-after (:e datom)))
                         (= page-id (page-of db-before (:e datom))))))))
        tx-data))

;;; What the main view shows

(defn- journals-route? []
  (contains? #{:home :all-journals} (state/get-current-route)))

(defn- displayed-page-ids
  "Pages of the journal feed that are on screen or scrolled past, in order."
  []
  (when-let [container (util/app-scroll-container-node)]
    (->> (array-seq (.querySelectorAll container ".journal-item"))
         ;; the first block of each day; embedded pages come later in it
         (keep #(some-> (.querySelector % ".ls-block[blockid]") (.getAttribute "blockid")))
         (keep #(some-> (db/entity [:block/uuid (uuid %)]) :block/page :db/id))
         distinct)))

(defn- shown-page-id []
  (let [name (state/get-current-page)]
    (:db/id (if-let [block-id (some-> name str parse-uuid)]
              (:block/page (db/entity [:block/uuid block-id]))
              (when name (db/entity [:block/name (util/page-name-sanity-lc (str name))]))))))

(defn sections
  "[{:title :entries}] for everything the main view shows: one page, or every
  loaded day of the journal feed, which gets titles."
  []
  (if (journals-route?)
    (->> (displayed-page-ids)
         (map (fn [id] {:title (:block/original-name (db/entity id))
                        :entries (:entries (build id))}))
         (filter (comp seq :entries)))
    (when-let [id (shown-page-id)]
      [{:entries (:entries (build id))}])))

;;; Jumping to a heading

(defn- block-element
  [block-uuid]
  (some-> (util/app-scroll-container-node)
          (.querySelector (str ".ls-block[blockid=\"" block-uuid "\"]"))))

(defn- flash!
  [el]
  (.add (.-classList el) "ls-outline-flash")
  (js/setTimeout #(.remove (.-classList el) "ls-outline-flash") 1600))

(defn- scroll-to-element!
  [el]
  (when-let [container (util/app-scroll-container-node)]
    (let [delta #(- (.-top (.getBoundingClientRect el))
                    (.-top (.getBoundingClientRect container))
                    16)]
      (.scrollBy container #js {:top (delta) :behavior "smooth"})
      (flash! el)
      ;; Blocks above may still be rendering (just expanded or loaded) and push
      ;; the target down; correct once the layout settles.
      (js/setTimeout (fn []
                       (let [d (delta)]
                         (when (> (js/Math.abs d) 24)
                           (.scrollBy container #js {:top d :behavior "smooth"}))))
                     700))))

(defn- scroll-when-rendered!
  [block-uuid tries]
  (if-let [el (block-element block-uuid)]
    (scroll-to-element! el)
    (when (pos? tries)
      (js/setTimeout #(scroll-when-rendered! block-uuid (dec tries)) 50))))

(defn- ensure-loaded!
  "Long pages render their first blocks and load the rest on scroll. Extend the
  page's loaded blocks up to the target, plus a screenful after it."
  [repo page-id block-id]
  (let [k [repo :frontend.db.react/page-blocks page-id]]
    (when-let [result (react/get-query-cached-result k)]
      (let [loaded @result]
        (when (and (seq loaded) (not (some #(= block-id (:db/id %)) loaded)))
          (let [db (db/get-db repo)
                start (:db/id (last loaded))
                up-to (model/get-paginated-blocks-no-cache db start {:end-id block-id})
                after (model/get-paginated-blocks-no-cache db block-id {:limit model/step-loading-blocks})
                more (map #(db/pull (:db/id %)) (concat up-to after))]
            (react/swap-new-result! k #(util/distinct-by :db/id (concat % more)))))))))

(defonce ^:private *last-jump (atom nil))

(defn- remember-jump! [block-uuid]
  (let [scroll-top (atom nil)]
    (reset! *last-jump {:block-uuid block-uuid :at (util/time-ms) :scroll-top scroll-top})
    ;; where the scroll came to rest
    (js/setTimeout #(reset! scroll-top (some-> (util/app-scroll-container-node) .-scrollTop)) 890)))

(defn jump-to-block!
  "Scroll the main view to a block of the current page, expanding collapsed
  parents and loading the page that far first. From a zoomed-in block or
  another page, open the block's page first."
  [block-uuid]
  (let [repo (state/get-current-repo)]
    (when-let [block (db/entity [:block/uuid block-uuid])]
      (remember-jump! block-uuid)
      (let [page (:block/page block)
            page-name (:block/name page)
            on-page? (or (and (= :page (state/get-current-route))
                              (= page-name (some-> (state/get-current-page) util/page-name-sanity-lc)))
                         ;; a day in the journal feed
                         (and (journals-route?)
                              (contains? (set (displayed-page-ids)) (:db/id page))))
            collapsed (->> (model/get-block-parents repo block-uuid)
                           (filter :block/collapsed?)
                           (map :block/uuid))
            go! (fn []
                  (ensure-loaded! repo (:db/id page) (:db/id block))
                  (scroll-when-rendered! block-uuid 40))]
        (doseq [id collapsed]
          (editor-handler/expand-block! id))
        (if on-page?
          (js/setTimeout go! (if (seq collapsed) 80 0))
          (do (route-handler/redirect-to-page! page-name)
              (js/setTimeout go! 300)))))))

(defn active-heading
  "Uuid of the heading the reader is in: the last one whose block starts above
  a line near the top of the main view."
  [uuids]
  (when-let [container (util/app-scroll-container-node)]
    (let [rect (.getBoundingClientRect container)
          scrollable? (> (.-scrollHeight container) (+ (.-clientHeight container) 4))
          at-bottom? (and scrollable?
                          (pos? (.-scrollTop container))
                          (>= (+ (.-scrollTop container) (.-clientHeight container))
                              (- (.-scrollHeight container) 4)))
          ;; at the very bottom the last headings can never reach the top line,
          ;; so take the last one on screen instead
          line (if at-bottom?
                 (- (.-bottom rect) 40)
                 (+ (.-top rect) 80))]
      (reduce (fn [active block-uuid]
                (if-let [el (block-element block-uuid)]
                  (if (<= (.-top (.getBoundingClientRect el)) line)
                    block-uuid
                    (reduced active))
                  active))
              nil
              uuids))))

;;; Next and previous heading

(defn- still-there?
  "Is the reader still where the last jump went? Then the next one continues
  from it, even while the page is scrolling or too short to scroll that far."
  [{:keys [block-uuid at scroll-top]}]
  (when block-uuid
    (or (< (- (util/time-ms) at) 900)
        (when-let [container (util/app-scroll-container-node)]
          (and (block-element block-uuid)
               (< (js/Math.abs (- (.-scrollTop container) (or @scroll-top -1000))) 4))))))

(defn current-heading
  "The heading the reader is at: the one just jumped to, or the one on screen."
  [uuids]
  (let [{:keys [block-uuid] :as last-jump} @*last-jump]
    (if (and (some #(= block-uuid %) uuids) (still-there? last-jump))
      block-uuid
      (active-heading uuids))))

(defn- step! [direction]
  (let [uuids (mapv :uuid (mapcat :entries (sections)))]
    (some-> (outline/neighbour uuids (current-heading uuids) direction)
            (jump-to-block!))))

(defn next-heading! [] (step! 1))
(defn prev-heading! [] (step! -1))
