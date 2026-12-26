(ns frontend.handler.tasks
  "Loading tasks for the Tasks page, and the actions on them."
  (:require [clojure.string :as string]
            [datascript.core :as d]
            [frontend.db :as db]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.page :as page-handler]
            [frontend.state :as state]
            [frontend.util :as util]
            [frontend.util.marker :as marker]
            [frontend.util.property :as property]
            [frontend.util.tasks :as tasks]
            [frontend.util.text :as text-util]
            [logseq.graph-parser.date-time-util :as date-time-util]))

(defn today []
  (tasks/js-date->day (js/Date.)))

;;; Loading

(defn- descendants-of [entity]
  (mapcat (fn [child] (cons child (descendants-of child))) (:block/_parent entity)))

(defn- template-blocks
  "Every block that lives inside a template."
  [db]
  (->> (d/datoms db :aevt :block/properties)
       (filter #(some? (:template (:v %))))
       (mapcat (fn [datom]
                 (let [root (d/entity db (:e datom))]
                   (cons root (descendants-of root)))))))

(defn- ->task [block]
  (let [page (:block/page block)
        properties (:block/properties block)]
    {:id (:db/id block)
     :uuid (:block/uuid block)
     :title (tasks/title (:block/content block))
     :marker (:block/marker block)
     :priority (:block/priority block)
     :scheduled (:block/scheduled block)
     :deadline (:block/deadline block)
     :repeated? (:block/repeated? block)
     :journal-day (:block/journal-day page)
     :page-name (or (:block/original-name page) (:block/name page))
     :postponed (js/parseInt (str (:postponed properties 0)) 10)
     :failed-day (tasks/iso->day (:failed properties))}))

(defn load-tasks
  "{:tasks [...] :template-titles #{...}} for the whole graph."
  [db]
  (let [templates (template-blocks db)
        template-ids (set (map :db/id templates))]
    {:tasks (->> (d/datoms db :aevt :block/marker)
                 (remove #(contains? template-ids (:e %)))
                 (map #(d/entity db (:e %)))
                 (filter :block/page)
                 (mapv ->task))
     :template-titles (->> templates
                           (filter :block/marker)
                           (map (comp tasks/title :block/content))
                           (remove tasks/placeholder?)
                           set)}))

;;; Actions

(defn- pull-block [{:keys [uuid]}]
  (db/pull [:block/uuid uuid]))

(defn- with-marker [content format new-marker]
  (first (marker/cycle-marker content nil new-marker format (state/get-preferred-workflow))))

(defn- update-content! [task f]
  (when-let [{:block/keys [content] :as block} (pull-block task)]
    (let [format (or (:block/format block) (state/get-preferred-format))]
      (editor-handler/save-block-if-changed! block (f content format)))))

(defn done! [task]
  (when-let [block (pull-block task)]
    ;; `check` moves a repeating task to its next date
    (editor-handler/check block)))

(defn undone! [task]
  (when-let [block (pull-block task)]
    (editor-handler/uncheck block)))

(defn toggle-doing! [{:keys [marker] :as task}]
  (update-content! task #(with-marker %1 %2 (if (contains? tasks/doing-markers marker) "TODO" "DOING"))))

(defn- scheduled-text [day]
  (let [weekday (get ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"] (.getDay (tasks/day->js-date day)))]
    (str "<" (tasks/day->iso day) " " weekday ">")))

(defn- reschedule! [{:keys [postponed deadline] :as task} day count?]
  (update-content!
   task
   (fn [content format]
     (let [content (cond-> (-> content
                               (with-marker format "TODO")
                               (text-util/remove-timestamp "scheduled"))
                     ;; a deadline earlier than the new date would keep it overdue
                     (and deadline (< deadline day)) (text-util/remove-timestamp "deadline"))
           content (text-util/add-timestamp content "scheduled" (scheduled-text day))]
       (if count?
         (property/insert-property format content :postponed (inc (or postponed 0)))
         content)))))

(defn postpone!
  "Move a task to `day`. Its journal entry stays where it was written, and
  `postponed::` counts how often this happened."
  [task day]
  (reschedule! task day true))

(defn move!
  "Give a task a day while planning. Only counts as postponed when the task was
  already due."
  [task day]
  (let [from (tasks/own-day task)]
    (when (not= from day)
      (reschedule! task day (boolean (and from (<= from (today)) (< from day)))))))

(defn move-block!
  "`move!` for any block, such as a goal dragged out of a plan."
  [uuid day]
  (when-let [block (db/entity [:block/uuid uuid])]
    (when (and (:block/page block) (not (:block/name block)))
      (move! (->task block) day))))

(defn drop!
  "It is no longer needed."
  [task]
  (update-content! task #(with-marker %1 %2 "CANCELED")))

(defn fail!
  "It was needed and did not happen. Stored as CANCELED so that every query,
  plugin and other Logseq version treats it as closed, and tagged so that the
  tag's page lists every failure."
  [task]
  (update-content!
   task
   (fn [content format]
     (let [[first-line & more] (string/split-lines (with-marker (tasks/strip-failed-tag content) format "CANCELED"))
           content (string/join "\n" (cons (str (string/trimr first-line) " " tasks/failed-tag) more))]
       (property/insert-property format content :failed (tasks/day->iso (today)))))))

(defn reopen!
  "Undo a failure: the task is due today."
  [task]
  (update-content!
   task
   (fn [content format]
     (-> (tasks/strip-failed-tag (property/remove-property format :failed content))
         (with-marker format "TODO")
         (text-util/remove-timestamp "scheduled")
         (text-util/add-timestamp "scheduled" (scheduled-text (today)))))))

;;; Writing into journals

(defn journal-title [day]
  (date-time-util/int->journal-title day (state/get-date-formatter)))

(defn ensure-journal!
  "Name of a day's journal page, created if needed."
  [day]
  (let [title (journal-title day)
        page-name (util/page-name-sanity-lc title)]
    (when-not (db/entity [:block/name page-name])
      (page-handler/create! title {:redirect? false :create-first-block? false :journal? true}))
    page-name))

(defn ensure-today-journal! []
  (ensure-journal! (today)))

(defn add!
  "Add a task to a day's journal, today's by default."
  ([text] (add! text (today)))
  ([text day]
   (let [text (string/trim text)]
     (when-not (string/blank? text)
       (editor-handler/api-insert-new-block! (str "TODO " text)
                                             {:page (ensure-journal! day)
                                              :edit-block? false
                                              :replace-empty-target? true})))))

(def ^:private diary-tag "diary")

(defn- diary-block
  "Today's block tagged #diary, where the planner templates keep the log."
  [page-name]
  (when-let [page (db/entity [:block/name page-name])]
    (->> (:block/_page page)
         (filter #(some (fn [ref] (= diary-tag (:block/name ref))) (:block/refs %)))
         (sort-by :db/id)
         first)))

(defn edit-when-rendered!
  "Put the cursor into a block that was just added, once it is on screen."
  [{:block/keys [uuid] :as block} retries]
  (if-let [node (util/get-first-block-by-id uuid)]
    (do
      (.scrollIntoView node #js {:block "center"})
      (editor-handler/edit-block! block :max uuid))
    (when (pos? retries)
      (js/setTimeout #(edit-when-rendered! block (dec retries)) 50))))

(defn- last-child [entity]
  (last (db/sort-by-left (:block/_parent entity) entity {:check? false})))

(defn write-diary!
  "Start a new line in today's diary block, or at the end of the day without
  one. A blank last line, as templates leave them, is used as it is."
  []
  (let [page-name (ensure-today-journal!)
        diary (diary-block page-name)
        parent (or diary (db/entity [:block/name page-name]))
        blank (when-let [block (last-child parent)]
                (when (and (string/blank? (:block/content block))
                           (empty? (:block/_parent block)))
                  (db/pull (:db/id block))))
        block (or blank
                  (editor-handler/api-insert-new-block!
                   ""
                   (merge {:edit-block? false}
                          (if diary
                            {:block-uuid (:block/uuid diary) :sibling? false}
                            {:page page-name}))))]
    (when block
      (edit-when-rendered! block 40))))
