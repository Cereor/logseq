(ns frontend.handler.notes
  "Quick notes: every note is its own page, tagged `note`."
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
            [frontend.util.page-property :as page-property]))

(def note-tag "note")

(def ^:private hidden-pages #{"contents" "favorites" note-tag})

;;; Loading

(defn- ->ms [t]
  (cond
    (number? t) t
    (instance? js/Date t) (.getTime t)
    :else 0))

(defn- property-true? [properties k]
  (= "true" (str (get properties k))))

(defn- quick-note? [page]
  (or (some #(= note-tag (:block/name %)) (:block/tags page))
      (let [tags (get-in page [:block/properties :tags])]
        (some #(= note-tag (string/lower-case (str %))) (if (coll? tags) tags [tags])))))

(defn- ->note [page]
  (let [properties (:block/properties page)]
    {:id (:db/id page)
     :name (:block/name page)
     :title (or (:block/original-name page) (:block/name page))
     :quick? (boolean (quick-note? page))
     :pinned? (property-true? properties :pinned)
     :archived? (property-true? properties :archived)
     ;; the file's own time also covers changes that arrived by sync
     :time (max (->ms (:block/updated-at page))
                (->ms (get-in page [:block/file :file/last-modified-at])))}))

(defn load-notes
  "Every page with a file of its own, except journals and whiteboards. Pages
  that only exist because something links to them have no file."
  [db]
  (->> (d/datoms db :aevt :block/file)
       (map #(d/entity db (:e %)))
       (remove #(or (:block/journal? %)
                    (= "whiteboard" (:block/type %))
                    (nil? (:block/name %))
                    (contains? hidden-pages (:block/name %))))
       (map ->note)
       notes/sort-notes
       vec))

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
                                                 :properties {:tags #{note-tag}
                                                              :created-at (util/time-ms)}})
          page (db/entity [:block/name page-name])]
      (when page
        (db/transact! [{:block/name note-tag}
                       {:db/id (:db/id page) :block/tags [[:block/name note-tag]]}])
        (doseq [content blocks]
          (editor-handler/api-insert-new-block! content {:page page-name :edit-block? false}))
        (outliner-file/sync-to-file {:db/id (:db/id page)})
        (discard-draft!)
        page-name))))

;;; Tile actions

(defn- set-flag! [{:keys [id name]} k on?]
  (let [pre-block (db/get-pre-block (state/get-current-repo) id)]
    (cond
      on?
      (page-property/add-property! name k "true")

      pre-block
      (let [prefix (str (cljs.core/name k) "::")
            content (->> (string/split-lines (:block/content pre-block))
                         (remove #(string/starts-with? (string/lower-case (string/triml %)) prefix))
                         (string/join "\n"))]
        (if (string/blank? content)
          (editor-handler/delete-block-aux! pre-block false)
          (editor-handler/save-block-if-changed! pre-block content))
        (db/transact! [{:db/id id
                        :block/properties (dissoc (:block/properties (db/entity id)) k)}])))))

(defn toggle-pin! [note]
  (set-flag! note :pinned (not (:pinned? note))))

(defn toggle-archive! [note]
  (set-flag! note :archived (not (:archived? note))))

(defn delete! [{:keys [name]}]
  (page-handler/delete! name (fn [] (route-handler/redirect! {:to :notes}))))

(defn open! [{:keys [name]}]
  (route-handler/redirect-to-page! name))
