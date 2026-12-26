(ns frontend.util.notes-test
  (:require [cljs.test :refer [deftest is testing]]
            [frontend.util.notes :as notes]))

(deftest parse-draft
  (is (nil? (notes/parse-draft {:title " " :body "\n \n"} "now")))
  (is (= {:title "Idea" :blocks ["one" "two"]}
         (notes/parse-draft {:title "Idea" :body "- one\n\n* two"} "now")))
  (is (= {:title "Dragon learns to cook" :blocks ["it burns soup"]}
         (notes/parse-draft {:body "Dragon learns to cook\nit burns soup"} "now")))
  (testing "a first line that had to change also stays in the body"
    (is (= {:title "app:-open" :blocks ["app://open"]}
           (notes/parse-draft {:body "app://open"} "now")))
    (let [long (apply str (repeat 20 "слово "))
          {:keys [title blocks]} (notes/parse-draft {:body long} "now")]
      (is (<= (count title) (inc notes/max-title-length)))
      (is (= 1 (count blocks)))))
  (is (= {:title "now" :blocks ["###"]} (notes/parse-draft {:body "###"} "now"))))

(deftest unique-title
  (is (= "a" (notes/unique-title "a" #{})))
  (is (= "a (3)" (notes/unique-title "a" #{"a" "a (2)"}))))

(deftest preview
  (is (= "Яблука - 5\nbold link Page" (notes/preview ["Яблука - 5" "tags:: x" "**bold** [link](http://x) [[Page]]"] 4)))
  (is (= "☐ Bake\n☑ Wash" (notes/preview ["TODO Bake\nSCHEDULED: <2026-12-27 Sun>" "DONE Wash" ""] 4)))
  (is (= "red" (notes/plain-text "=={red}red==")))
  (is (= "a\nb" (notes/plain-text "a\n```js\nx\ny\n```\nb")))
  (is (= "a" (notes/plain-text "a\n#+BEGIN_QUERY\n{:title 1\n :query 2}\n#+END_QUERY")))
  (is (= "a\nb" (notes/preview ["a" "b" "c"] 2))))

(deftest layout
  (is (= [[1 3 5] [2 4]] (notes/columns 2 [1 2 3 4 5])))
  (is (= ["pinned" "new" "old"]
         (map :title (notes/sort-notes [{:title "old" :time 1} {:title "new" :time 5} {:title "pinned" :time 0 :pinned? true}])))))
