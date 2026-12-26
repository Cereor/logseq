(ns frontend.handler.notes
  "Notes: ordinary pages marked with the hidden property `ls-type:: note`, so
  that only what was meant as a note shows up on the wall."
  (:require [clojure.string :as string]
            [datascript.core :as d]
            [frontend.db :as db]
            [frontend.db.model :as db-model]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.page :as page-handler]
            [frontend.handler.route :as route-handler]
            [frontend.modules.outliner.file :as outliner-file]
            [frontend.state :as state]
            [frontend.storage :as storage]
            [frontend.util :as util]
            [frontend.util.notes :as notes]
            [frontend.util.page-property :as page-property]
            [frontend.util.planner :as planner]))

(def ^:private note-type "note")

(def ^:private hidden-pages #{"contents" "favorites" note-type})

;;; Loading

(defn- ->ms [t]
  (cond
    (number? t) t
    (instance? js/Date t) (.getTime t)
    :else 0))

(defn- property-true? [properties k]
  (= "true" (str (get properties k))))

(defn note? [page]
  (let [{:keys [ls-type tags]} (:block/properties page)]
    (boolean
     (or (= note-type (some-> ls-type name))
         ;; how 0.10.20 marked them
         (some #(= note-type (string/lower-case (str %))) (if (coll? tags) tags [tags]))))))

(defn- ->note [page]
  (let [properties (:block/properties page)]
    {:id (:db/id page)
     :name (:block/name page)
     :title (or (:block/original-name page) (:block/name page))
     :note? (note? page)
     :pinned? (property-true? properties :pinned)
     :archived? (property-true? properties :archived)
     ;; the file's own time also covers changes that arrived by sync
     :time (max (->ms (:block/updated-at page))
                (->ms (get-in page [:block/file :file/last-modified-at])))}))

(defn- template-pages
  "Ids of the pages that hold templates."
  [db]
  (->> (d/datoms db :aevt :block/properties)
       (filter #(some? (:template (:v %))))
       (map #(:db/id (:block/page (d/entity db (:e %)))))
       set))

(defn- own-text? [page]
  (some #(and (not (:block/pre-block? %)) (not (string/blank? (:block/content %))))
        (:block/_page page)))

(defn- could-be-note?
  "Leaves out pages that Logseq, plugins and file sync made: plans, templates,
  PDF highlights, sync conflicts and empty pages."
  [page templates]
  (let [name (:block/name page)]
    (not (or (contains? hidden-pages name)
             (contains? templates (:db/id page))
             (planner/period-page? name)
             (string/includes? name "sync-conflict")
             (string/starts-with? name "hls__")
             (not (own-text? page))))))

(defn load-notes
  "{:notes [...] :others [...]}: the notes, and the pages that could become one.
  Pages that only exist because something links to them have no file."
  [db]
  (let [templates (template-pages db)
        {notes true others false}
        (->> (d/datoms db :aevt :block/file)
             (map #(d/entity db (:e %)))
             (remove #(or (:block/journal? %)
                          (= "whiteboard" (:block/type %))
                          (nil? (:block/name %))))
             (group-by note?))]
    {:notes (vec (notes/sort-notes (map ->note notes)))
     :others (->> others
                  (filter #(could-be-note? % templates))
                  (map ->note)
                  (sort-by (comp - :time))
                  vec)}))

(def ^:private preview-blocks 8)

(defn- leading-blocks
  "The page's first blocks in reading order."
  [entity]
  (->> (db-model/sort-by-left (:block/_parent entity) entity {:check? false})
       (remove :block/pre-block?)
       (mapcat (fn [block] (lazy-seq (cons block (leading-blocks block)))))
       (take preview-blocks)))

(defn preview [note-id max-lines]
  (when-let [page (db/entity note-id)]
    (notes/preview (map :block/content (leading-blocks page)) max-lines)))

;;; Draft, kept in storage on every keystroke so a killed app loses nothing

(defn- draft-key []
  (str "ls-note-draft/" (state/get-current-repo)))

(defn load-draft []
  (or (storage/get (draft-key)) {:title "" :body ""}))

(defn save-draft! [draft]
  (storage/set (draft-key) draft))

(defn discard-draft! []
  (storage/remove (draft-key)))

(defn- fallback-title []
  (let [d (js/Date.)
        pad #(.padStart (str %) 2 "0")]
    (str "Note " (.getFullYear d) "-" (pad (inc (.getMonth d))) "-" (pad (.getDate d))
         " " (pad (.getHours d)) "." (pad (.getMinutes d)))))

(defn- page-taken? [title]
  (some? (:block/file (db/entity [:block/name (util/page-name-sanity-lc title)]))))

(defn commit-draft!
  "Save the draft as a page. Returns the page name, or nil for an empty draft."
  []
  (when-let [{:keys [title blocks]} (notes/parse-draft (load-draft) (fallback-title))]
    (let [title (notes/unique-title title page-taken?)
          page-name (page-handler/create! title {:redirect? false
                                                 :create-first-block? false
                                                 :split-namespace? false
                                                 :properties {:ls-type note-type
                                                              :created-at (util/time-ms)}})
          page (db/entity [:block/name page-name])]
      (when page
        (doseq [content blocks]
          (editor-handler/api-insert-new-block! content {:page page-name :edit-block? false}))
        (outliner-file/sync-to-file {:db/id (:db/id page)})
        (discard-draft!)
        page-name))))

;;; Tile actions

(defn- set-property! [{:keys [id name]} k value]
  (if value
    (page-property/add-property! name k value)
    (when-let [pre-block (page-property/remove-property! id k)]
      (editor-handler/delete-block-aux! pre-block false))))

(defn toggle-pin! [note]
  (set-property! note :pinned (when-not (:pinned? note) "true")))

(defn toggle-archive! [note]
  (set-property! note :archived (when-not (:archived? note) "true")))

(defn- remove-legacy-tag! [{:keys [id] :as note}]
  (let [tags (get-in (db/entity id) [:block/properties :tags])
        tags (if (coll? tags) tags (when tags [tags]))
        kept (remove #(= note-type (string/lower-case (str %))) tags)]
    (when (not= (count tags) (count kept))
      (set-property! note :tags (when (seq kept)
                                  (string/join ", " (map #(str "[[" % "]]") kept)))))))

(defn add-to-notes! [{:keys [id] :as note}]
  (set-property! note :ls-type note-type)
  ;; left over from an earlier time on the wall, it would go straight to the archive
  (when (property-true? (:block/properties (db/entity id)) :archived)
    (set-property! note :archived nil)))

(defn remove-from-notes!
  "Take it off the wall. The page itself stays."
  [note]
  (remove-legacy-tag! note)
  (set-property! note :ls-type nil))

(defn delete! [{:keys [name]}]
  (page-handler/delete! name (fn [] (route-handler/redirect! {:to :notes}))))

(defn open! [{:keys [name]}]
  (route-handler/redirect-to-page! name))
