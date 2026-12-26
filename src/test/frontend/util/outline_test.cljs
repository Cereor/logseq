(ns frontend.util.outline-test
  (:require [cljs.test :refer [are deftest is testing]]
            [frontend.util.outline :as outline]))

(defn- nodes
  "Build outline input from a nested spec [content & children], numbering ids in
  document order."
  [spec]
  (let [counter (atom 0)]
    (letfn [(walk [[content & children] depth ancestors]
              (let [id (swap! counter inc)
                    heading (second (re-find #"^(#{1,6}) " content))
                    node {:id id
                          :uuid (str "u" id)
                          :depth depth
                          :ancestor-ids ancestors
                          :has-children? (boolean (seq children))
                          :heading (some-> heading count)
                          :content content}]
                (cons node (mapcat #(walk % (inc depth) (conj ancestors id)) children))))]
      (vec (mapcat #(walk % 1 #{}) spec)))))

(defn- shape
  "[title level] pairs of an outline."
  [spec]
  (mapv (juxt :title :level) (:entries (outline/build (nodes spec)))))

(deftest heading-rank
  (are [heading depth rank] (= rank (outline/heading-rank heading depth))
    1 1 1
    3 5 3
    9 1 6
    true 1 2
    true 7 6
    nil 1 nil
    false 1 nil))

(deftest heading-title
  (are [content title] (= title (outline/heading-title content))
    "## Scene 1" "Scene 1"
    "# **Act** one" "Act one"
    "## TODO [#A] Fix the [[Intro]]" "Fix the Intro"
    "### =={red}Shot{x}==" "Shot{x}"
    "heading:: true\n# Real title" "Real title"
    "# Title\nid:: 123\nmore text" "Title"))

(deftest count-words
  (is (= 3 (outline/count-words "# Hello **big** world")))
  (is (= 4 (outline/count-words "Привіт, як справи друже")))
  (is (= 2 (outline/count-words "two words\nheading:: true\ncollapsed:: true")))
  (is (= 0 (outline/count-words "- --- !!"))))

(deftest speaking-time
  (is (= "1:00" (outline/speaking-time 150)))
  (is (= "0:30" (outline/speaking-time 75)))
  (is (= "0:00" (outline/speaking-time 0))))

(deftest nested-structure
  (testing "headings nested in the block tree nest in the outline"
    (is (= [["Act 1" 0] ["Scene 1" 1] ["Shot A" 2] ["Scene 2" 1] ["Act 2" 0]]
           (shape [["# Act 1"
                    ["## Scene 1" ["### Shot A"]]
                    ["## Scene 2"]]
                   ["# Act 2"]])))))

(deftest flat-structure
  (testing "flat markdown headings nest by rank"
    (is (= [["Act 1" 0] ["Scene 1" 1] ["Scene 2" 1] ["Act 2" 0]]
           (shape [["# Act 1"] ["## Scene 1"] ["text"] ["## Scene 2"] ["# Act 2"]]))))

  (testing "a heading after a deeper one closes it"
    (is (= [["Act" 0] ["Scene" 1] ["Interlude" 0]]
           (shape [["# Act" ["## Scene"]]
                   ["## Interlude"]])))))

(deftest headings-inside-text-blocks
  (testing "a heading under a plain block still nests under the section above"
    (is (= [["Act" 0] ["Scene" 1]]
           (shape [["# Act"] ["notes" ["## Scene"]]])))))

(deftest section-words
  (let [{:keys [entries total-words]}
        (outline/build (nodes [["intro text here"]
                               ["# Act" ["one two"] ["## Scene" ["three four five"]] ["six"]]
                               ["# End"]]))
        by-title (into {} (map (juxt :title identity) entries))]
    (testing "text owned by a nested heading counts toward it, the rest to its parent"
      (is (= 4 (:words (by-title "Act"))))         ; Act + one two + six
      (is (= 4 (:words (by-title "Scene")))))      ; Scene + three four five
    (testing "totals include sub-sections"
      (is (= 8 (:total-words (by-title "Act"))))
      (is (= 1 (:total-words (by-title "End")))))
    (testing "the page total includes text before the first heading"
      (is (= 12 total-words)))))

(deftest auto-headings
  (testing "heading:: true takes its rank from the depth"
    (let [{:keys [entries]} (outline/build [{:id 1 :uuid "a" :depth 1 :ancestor-ids #{}
                                             :has-children? true :heading true :content "Top"}
                                            {:id 2 :uuid "b" :depth 2 :ancestor-ids #{1}
                                             :has-children? false :heading true :content "Child"}])]
      (is (= [[2 0] [3 1]] (mapv (juxt :rank :level) entries))))))

(deftest visible-entries
  (let [entries (:entries (outline/build (nodes [["# A" ["## B" ["### C"]] ["## D"]] ["# E"]])))
        ids (fn [visible] (mapv :title visible))
        id-of (fn [title] (:id (first (filter #(= title (:title %)) entries))))]
    (is (= ["A" "B" "C" "D" "E"] (ids (outline/visible-entries entries #{}))))
    (is (= ["A" "B" "D" "E"] (ids (outline/visible-entries entries #{(id-of "B")}))))
    (is (= ["A" "E"] (ids (outline/visible-entries entries #{(id-of "A") (id-of "B")}))))
    (is (outline/has-children? entries 0))
    (is (not (outline/has-children? entries 2)))))

(deftest bold-headings
  (is (every? outline/bold-heading? ["**Focus of the week**" "**What worked:** #SUCCESS" "**Plan**:"
                                     "**🎯 Goals** #[[deep work]]\ncollapsed:: true"]))
  (is (not-any? outline/bold-heading? ["**Important** read this first" "plain" "**a** and **b**" "" nil
                                       "TODO **Call**"])))

(deftest neighbours
  (is (= "b" (outline/neighbour ["a" "b" "c"] "a" 1)))
  (is (= "a" (outline/neighbour ["a" "b" "c"] "b" -1)))
  (is (= "a" (outline/neighbour ["a" "b"] nil 1)))
  (is (nil? (outline/neighbour ["a" "b"] nil -1)))
  (is (nil? (outline/neighbour ["a" "b"] "a" -1)))
  (is (nil? (outline/neighbour ["a" "b"] "b" 1))))
