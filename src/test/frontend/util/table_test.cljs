(ns frontend.util.table-test
  (:require [cljs.test :refer [are deftest is testing]]
            [clojure.string :as string]
            [frontend.util.table :as table]))

(def ^:private simple
  "The canonical (re-serialized) form, so round-trip assertions are exact."
  (string/join "\n" ["| Name | Age |"
                     "| ---- | --: |"
                     "| Ann  | 30  |"
                     "| Bo   | 4   |"]))

(deftest split-cells
  (testing "outer pipes are dropped and cells trimmed"
    (is (= ["a" "b" "c"] (table/split-cells "| a | b | c |")))
    (is (= ["a" "b"] (table/split-cells "a|b"))))

  (testing "escaped pipes stay inside the cell"
    (is (= ["a\\|b" "c"] (table/split-cells "| a\\|b | c |"))))

  (testing "empty cells are preserved"
    (is (= ["" "b" ""] (table/split-cells "|  | b |  |")))))

(deftest delimiter-row?
  (are [line expected] (= expected (boolean (table/delimiter-row? line)))
    "|---|---|" true
    "| :--- | ---: | :-: |" true
    "| --- | x |" false
    "| Name | Age |" false
    "not a table" false))

(deftest table-regions
  (testing "finds each table and its line range"
    (is (= [{:start 0 :end 4}] (table/table-regions simple)))
    (is (= [{:start 1 :end 4} {:start 6 :end 8}]
           (table/table-regions
            (string/join "\n" ["intro"
                               "| a | b |"
                               "|---|---|"
                               "| 1 | 2 |"
                               ""
                               "middle"
                               "| c |"
                               "|---|"])))))

  (testing "a header row without a delimiter is not a table"
    (is (= [] (table/table-regions "| a | b |\n| 1 | 2 |"))))

  (testing "pipes inside a fenced code block are ignored"
    (is (= [] (table/table-regions
               (string/join "\n" ["```" "| a | b |" "|---|---|" "```"]))))))

(deftest parse-lines
  (let [t (table/parse-lines (string/split-lines simple))]
    (is (= ["Name" "Age"] (:header t)))
    (is (= [nil :right] (:aligns t)))
    (is (= [["Ann" "30"] ["Bo" "4"]] (:rows t))))

  (testing "ragged rows are padded to the widest row"
    (let [t (table/parse-lines ["| a |" "|---|" "| 1 | 2 | 3 |"])]
      (is (= ["a" "" ""] (:header t)))
      (is (= [nil nil nil] (:aligns t)))
      (is (= [["1" "2" "3"]] (:rows t))))))

(deftest serialize
  (testing "round-trips and pads to a readable width"
    (is (= simple (table/serialize (table/parse-lines (string/split-lines simple))))))

  (testing "alignment markers survive"
    (let [t (-> (table/parse-lines (string/split-lines simple))
                (table/set-align 0 :center)
                (table/set-align 1 :left))]
      (is (= "| :--: | :-- |" (second (string/split-lines (table/serialize t)))))))

  (testing "narrow columns still emit a legal delimiter"
    (is (= "| a   |\n| --- |" (table/serialize {:header ["a"] :aligns [nil] :rows []}))))

  (testing "the starter table the /Table command inserts is parseable"
    (let [starter (table/serialize {:header ["Column 1" "Column 2"]
                                    :aligns [nil nil]
                                    :rows [["" ""]]})]
      (is (= [{:start 0 :end 3}] (table/table-regions starter)))
      (is (= {:header ["Column 1" "Column 2"] :aligns [nil nil] :rows [["" ""]]}
             (table/parse-lines (string/split-lines starter)))))))

(deftest get-table-and-replace
  (let [content (str "before\n" simple "\nafter")]
    (testing "reads the table at an index along with its region"
      (let [t (table/get-table content 0)]
        (is (= ["Name" "Age"] (:header t)))
        (is (= {:start 1 :end 5} (:region t))))
      (is (nil? (table/get-table content 1))))

    (testing "writes it back in place, leaving the rest of the block alone"
      (let [t (-> (table/get-table content 0) (table/set-cell 0 0 "Zoe"))
            updated (table/replace-table content 0 t)]
        (is (string/starts-with? updated "before\n"))
        (is (string/ends-with? updated "\nafter"))
        (is (string/includes? updated "| Zoe"))
        (is (not (string/includes? updated "| Ann")))))))

(deftest structural-edits
  (let [t (table/parse-lines (string/split-lines simple))]
    (testing "insert-col widens every row and defaults to no alignment"
      (let [t' (table/insert-col t 1)]
        (is (= ["Name" "" "Age"] (:header t')))
        (is (= [nil nil :right] (:aligns t')))
        (is (= [["Ann" "" "30"] ["Bo" "" "4"]] (:rows t')))))

    (testing "delete-col drops the column everywhere"
      (let [t' (table/delete-col t 0)]
        (is (= ["Age"] (:header t')))
        (is (= [:right] (:aligns t')))
        (is (= [["30"] ["4"]] (:rows t')))))

    (testing "move-col carries the alignment along"
      (let [t' (table/move-col t 1 0)]
        (is (= ["Age" "Name"] (:header t')))
        (is (= [:right nil] (:aligns t')))
        (is (= [["30" "Ann"] ["4" "Bo"]] (:rows t')))))

    (testing "rows"
      (is (= 3 (count (:rows (table/insert-row t 1)))))
      (is (= [["Ann" "30"] ["" ""] ["Bo" "4"]] (:rows (table/insert-row t 1))))
      (is (= [["Ann" "30"]] (:rows (table/delete-row t 1))))
      (is (= [["Bo" "4"] ["Ann" "30"]] (:rows (table/move-row t 0 1)))))

    (testing "out of range edits are no-ops"
      (is (= t (table/delete-row t 9)))
      (is (= t (table/delete-col t 9)))
      (is (= t (table/move-row t 0 9))))))

(deftest set-cell
  (let [t (table/parse-lines (string/split-lines simple))]
    (testing "the header is addressed with :header"
      (is (= ["Who" "Age"] (:header (table/set-cell t :header 0 "Who")))))

    (testing "a cell can never break the row onto a second line"
      (is (= "one two" (get-in (table/set-cell t 0 0 "one\ntwo") [:rows 0 0])))
      (is (= "a\\|b" (get-in (table/set-cell t 0 0 "a|b") [:rows 0 0])))
      ;; header + delimiter + 2 rows, i.e. the newline did not split the row
      (is (= 4 (count (string/split-lines (table/serialize (table/set-cell t 0 0 "x\ny")))))))))

(deftest style-encoding
  (testing "round-trips through the property value"
    (let [raw (table/encode-style nil 0 {:cols {1 {:bg "blue"}}})]
      (is (= {:cols {1 {:bg "blue"}}} (table/decode-style raw 0)))
      (is (nil? (table/decode-style raw 1)))))

  (testing "styles for sibling tables in the same block are kept apart"
    (let [raw (-> (table/encode-style nil 0 {:zebra true})
                  (table/encode-style 1 {:cols {0 {:bold true}}}))]
      (is (= {:zebra true} (table/decode-style raw 0)))
      (is (= {:cols {0 {:bold true}}} (table/decode-style raw 1)))))

  (testing "an empty style drops the entry, and the last one drops the property"
    (let [raw (table/encode-style nil 0 {:zebra true})]
      (is (nil? (table/encode-style raw 0 {})))))

  (testing "clearing a color drops just that key"
    (let [style {:cols {1 {:bg "blue" :fg "gray"}}}
          cleared (assoc-in style [:cols 1 :bg] nil)]
      (is (= {:cols {1 {:fg "gray"}}}
             (table/decode-style (table/encode-style nil 0 cleared) 0)))))

  (testing "clearing the last color drops the property entirely"
    (let [raw (table/encode-style nil 0 {:cols {1 {:bg "blue"}}})
          cleared (assoc-in (table/decode-style raw 0) [:cols 1 :bg] nil)]
      (is (nil? (table/encode-style raw 0 cleared)))))

  (testing "toggling a style back off does not leave a false behind"
    (let [raw (table/encode-style nil 0 {:cols {0 {:bold true}}})
          toggled (update-in (table/decode-style raw 0) [:cols 0 :bold] not)]
      (is (nil? (table/encode-style raw 0 toggled)))))

  (testing "a corrupt property value is ignored rather than thrown"
    (is (nil? (table/decode-style "{oops" 0)))
    (is (nil? (table/decode-style "not-a-map" 0)))))

(deftest color->css
  (testing "palette names resolve to theme variables"
    (is (= "var(--ls-table-color-blue-bg)" (table/color->css "blue" :bg)))
    (is (= "var(--ls-table-color-blue-fg)" (table/color->css "blue" :fg))))

  (testing "hex is stored without the leading # so it never reads as a tag"
    (is (= "#1c7ed6" (table/color->css "1c7ed6" :bg)))
    (is (= "#f00" (table/color->css "f00" :bg))))

  (testing "anything else is refused"
    (are [color] (nil? (table/color->css color :bg))
      nil "" "javascript:alert(1)" "url(x)" "nosuchcolor")))

(deftest style-column-shifting
  (let [style {:cols {0 {:bg "red"} 2 {:bg "blue"}}}]
    (is (= {:cols {0 {:bg "red"} 3 {:bg "blue"}}} (table/style-insert-col style 1)))
    (is (= {:cols {0 {:bg "red"} 1 {:bg "blue"}}} (table/style-delete-col style 1)))
    (is (= {:cols {0 {:bg "blue"} 1 {:bg "red"}}} (table/style-move-col style 2 0)))
    (is (= {:cols {1 {:bg "blue"}}} (table/style-delete-col style 0)))))
