(ns frontend.handler.outline-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [datascript.core :as d]
            [frontend.db :as db]
            [frontend.handler.outline :as outline-handler]
            [frontend.test.helper :as test-helper :refer [load-test-files]]))

(use-fixtures :each test-helper/start-and-destroy-db)

(def ^:private script
  (string/join "\n"
               ["title:: Script"
                ""
                "- Logline: a villager becomes the Godfather"
                "- # Act 1"
                "\t- ## Scene 1"
                "\t\t- ### Shot 1A"
                "\t\t- VO: Every empire starts with iron."
                "\t- ## Scene 2"
                "- # Act 2"
                "\t- notes"
                "\t  collapsed:: true"
                "\t\t- ## Hidden scene"
                "- ## Flat scene after act 2"
                "- heading block"
                "  heading:: true"]))

(deftest page-nodes-and-outline
  (load-test-files [{:file/path "pages/script.md" :file/content script}])
  (let [page (db/entity [:block/name "script"])
        nodes (outline-handler/page-nodes page)
        {:keys [entries total-words]} (outline-handler/build (:db/id page))]
    (testing "blocks come in document order with depth and ancestry, page properties skipped"
      (is (= ["Logline: a villager becomes the Godfather" "# Act 1" "## Scene 1" "### Shot 1A"]
             (take 4 (map :content nodes))))
      (is (= [1 1 2 3] (take 4 (map :depth nodes))))
      (let [shot (nth nodes 3)]
        (is (= 2 (count (:ancestor-ids shot))))))
    (testing "headings, including one inside a collapsed block, nest as written"
      (is (= [["Act 1" 0] ["Scene 1" 1] ["Shot 1A" 2] ["Scene 2" 1]
              ;; Act 2 has child blocks, so a top-level sibling after it is not
              ;; inside it even though its heading rank is lower
              ["Act 2" 0] ["Hidden scene" 1] ["Flat scene after act 2" 0]
              ["heading block" 0]]
             (mapv (juxt :title :level) entries))))
    (testing "section words roll up"
      (is (= 8 (:words (first (filter #(= "Shot 1A" (:title %)) entries))))
          "the VO line belongs to the shot above it")
      (is (pos? total-words)))))

(deftest touches-page
  (load-test-files [{:file/path "pages/a.md" :file/content "- # A heading"}
                    {:file/path "pages/b.md" :file/content "- other"}])
  (let [conn (db/get-db test-helper/test-db false)
        page-a (:db/id (db/entity [:block/name "a"]))
        block-b (first (:block/_page (db/entity [:block/name "b"])))
        block-a (first (:block/_page (db/entity [:block/name "a"])))
        report (fn [block content]
                 (d/with @conn [[:db/add (:db/id block) :block/content content]]))]
    (is (outline-handler/touches-page? (report block-a "- # Renamed") page-a))
    (is (not (outline-handler/touches-page? (report block-b "- changed") page-a)))))
