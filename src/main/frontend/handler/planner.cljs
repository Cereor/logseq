(ns frontend.handler.planner
  "Plan pages for weeks, months and quarters."
  (:require [clojure.string :as string]
            [frontend.db :as db]
            [frontend.db.model :as db-model]
            [frontend.handler.editor :as editor-handler]
            [frontend.handler.page :as page-handler]
            [frontend.handler.tasks :as tasks-handler]
            [frontend.state :as state]
            [frontend.util :as util]
            [frontend.util.planner :as planner]
            [frontend.util.tasks :as tasks]))

(defn plan-page
  "The page entity of a plan, or nil when nothing was written on it yet."
  [page-name]
  (let [page (db/entity [:block/name (util/page-name-sanity-lc page-name)])]
    (when (seq (:block/_parent page))
      page)))

(defn template
  "[name id] of the user's template for this kind of plan."
  [view]
  (planner/template-for view (db-model/get-all-templates)))

(defn insert-template!
  "Add a template at the end of a page."
  [page-name template-id]
  (let [page (db/entity [:block/name page-name])
        blocks (db-model/sort-by-left (:block/_parent page) page {:check? false})
        target (or (last blocks)
                   (editor-handler/api-insert-new-block! "" {:page page-name :edit-block? false}))]
    (editor-handler/insert-template! nil template-id
                                     {:target (db/pull [:block/uuid (:block/uuid target)])
                                      :sibling? true
                                      :replace-empty-target? true})))

(defn- first-blank-block
  "The first empty line of a page, in reading order."
  [entity]
  (->> (db-model/sort-by-left (:block/_parent entity) entity {:check? false})
       (some (fn [block]
               (if (string/blank? (:block/content block))
                 block
                 (first-blank-block block))))))

(defn create-plan!
  "Create the plan page, filled from a template when an id is given, and put the
  cursor where the first goal goes."
  [title template-id]
  (page-handler/create! title {:redirect? false :create-first-block? false})
  (let [page-name (util/page-name-sanity-lc title)
        edit-first! (fn []
                      (when-let [block (first-blank-block (db/entity [:block/name page-name]))]
                        (tasks-handler/edit-when-rendered! (db/pull (:db/id block)) 40)))]
    (if template-id
      (do
        (insert-template! page-name template-id)
        ;; inserting opens the template's last line, a moment later
        (js/setTimeout (fn []
                         (state/clear-edit!)
                         (edit-first!))
                       150))
      (do
        (editor-handler/api-insert-new-block! "" {:page page-name :edit-block? false})
        (edit-first!)))))

;;; What the planner leaves out of a plan page

(defn- generated? [content]
  (or (string/includes? content "#+BEGIN_QUERY")
      (string/includes? content "{{query")
      (string/includes? content "{{embed")))

(defn- generated-section?
  "A section whose lines are all queries or embedded pages. The planner shows
  the same tasks itself, and embedding a week of journals makes it slow."
  [block]
  (let [contents (->> (tree-seq (comp seq :block/_parent) :block/_parent block)
                      rest
                      (map :block/content)
                      (remove string/blank?))]
    (if (seq contents)
      (every? generated? contents)
      (generated? (or (:block/content block) "")))))

(defn generated-sections
  "Ids of the top blocks to leave out."
  [page]
  (->> (:block/_parent page)
       (filter generated-section?)
       (map :db/id)
       set))

(defn goals
  "The goals on a plan page, [{:id :title :status}]: the lines right below its
  headings, whether they are tasks or not."
  [page-name]
  (when-let [page (plan-page page-name)]
    (let [hidden (generated-sections page)
          children #(db-model/sort-by-left (:block/_parent %) % {:check? false})]
      (for [section (children page)
            :when (not (contains? hidden (:db/id section)))
            block (children section)
            :let [title (tasks/title (:block/content block))]
            :when (not (or (tasks/placeholder? title) (generated? (:block/content block))))]
        {:id (:db/id block)
         :title title
         :status (planner/goal-status {:marker (:block/marker block) :title title})}))))
