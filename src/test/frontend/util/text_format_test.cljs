(ns frontend.util.text-format-test
  (:require [cljs.test :refer [are deftest is testing]]
            [frontend.util.text-format :as tf]))

(defn- select
  "Selection [start end] of the first occurrence of `needle` in `s`."
  [s needle]
  (let [i (.indexOf s needle)]
    [i (+ i (count needle))]))

(defn- run
  "Apply f to the selection of `needle` and return the new value plus the text
  the new selection covers."
  [f s needle & args]
  (let [[start end] (select s needle)
        {:keys [value start end]} (apply f s start end args)]
    [value (subs value start end)]))

(deftest parse-style
  (are [body expected] (= expected (tf/parse-style body))
    "red" {:bg "red"}
    "text:blue" {:fg "blue"}
    "fg:Blue" {:fg "blue"}
    "red text:blue" {:bg "red" :fg "blue"}
    "#FF8800" {:bg "#ff8800"}
    "text:#abc" {:fg "#abc"}
    "notacolor" nil
    "red green" nil
    "red text:nope" nil
    "" nil
    "ff8800" nil))

(deftest split-style-token
  (is (= [{:bg "red"} "hello"] (tf/split-style-token "{red}hello")))
  (is (= [{:bg "red" :fg "blue"} " x"] (tf/split-style-token "{red text:blue} x")))
  (testing "ordinary braces are not a style"
    (is (nil? (tf/split-style-token "{not a style}")))
    (is (nil? (tf/split-style-token "hello {red}")))))

(deftest style->token
  (is (= "{red}" (tf/style->token {:bg "red"})))
  (is (= "{text:blue}" (tf/style->token {:fg "blue"})))
  (is (= "{red text:blue}" (tf/style->token {:bg "red" :fg "blue"})))
  (testing "the theme default can only be spelled out next to a text color"
    (is (nil? (tf/style->token {:bg :default})))
    (is (= "{yellow text:red}" (tf/style->token {:bg :default :fg "red"})))))

(deftest style->css
  (is (= {:class "ls-hl ls-hl-bg-red" :style {}} (tf/style->css {:bg "red"})))
  (is (= {:class "ls-hl ls-hl-fg-blue ls-hl-no-bg" :style {}} (tf/style->css {:fg "blue"})))
  (is (= {:class "ls-hl" :style {:background-color "#ff0000" :color "#00f"}}
         (tf/style->css {:bg "#ff0000" :fg "#00f"}))))

(deftest toggle-marker
  (testing "wraps and keeps the inner text selected"
    (is (= ["say **hello** now" "hello"] (run tf/toggle-marker "say hello now" "hello" "**"))))

  (testing "unwraps when the markers sit just outside the selection"
    (is (= ["say hello now" "hello"] (run tf/toggle-marker "say **hello** now" "hello" "**"))))

  (testing "unwraps when the selection includes the markers"
    (is (= ["say hello now" "hello"] (run tf/toggle-marker "say **hello** now" "**hello**" "**"))))

  (testing "a trailing space from a double click is not wrapped"
    (let [{:keys [value]} (tf/toggle-marker "say hello now" 4 10 "**")]
      (is (= "say **hello** now" value))))

  (testing "italic inside bold adds a layer instead of eating a bold star"
    (is (= ["***hi***" "hi"] (run tf/toggle-marker "**hi**" "hi" "*")))
    (is (= ["**hi**" "hi"] (run tf/toggle-marker "***hi***" "hi" "*")))))

(deftest apply-style-wrap
  (testing "a color wraps a plain selection"
    (is (= ["a =={red}word== b" "word"] (run tf/apply-style "a word b" "word" "==" :bg "red")))
    (is (= ["a =={text:blue}word== b" "word"] (run tf/apply-style "a word b" "word" "==" :fg "blue"))))

  (testing "the plain highlight button"
    (is (= ["a ==word== b" "word"] (run tf/apply-style "a word b" "word" "==" :bg :default))))

  (testing "org format uses its own marker"
    (is (= ["^^{green}x^^" "x"] (run tf/apply-style "x" "x" "^^" :bg "green"))))

  (testing "clearing a selection with no highlight changes nothing"
    (is (= ["a word b" "word"] (run tf/apply-style "a word b" "word" "==" :bg nil)))))

(deftest apply-style-existing
  (testing "recoloring replaces the token"
    (is (= ["=={blue}word==" "word"] (run tf/apply-style "=={red}word==" "word" "==" :bg "blue"))))

  (testing "the same color again toggles it off"
    (is (= ["word" "word"] (run tf/apply-style "=={red}word==" "word" "==" :bg "red")))
    (is (= ["word" "word"] (run tf/apply-style "==word==" "word" "==" :bg :default))))

  (testing "background and text color combine"
    (is (= ["=={red text:blue}word==" "word"]
           (run tf/apply-style "=={red}word==" "word" "==" :fg "blue"))))

  (testing "removing one kind keeps the other"
    (is (= ["=={text:blue}word==" "word"]
           (run tf/apply-style "=={red text:blue}word==" "word" "==" :bg nil))))

  (testing "a text color on a plain highlight keeps a visible background"
    (is (= ["=={yellow text:red}word==" "word"]
           (run tf/apply-style "==word==" "word" "==" :fg "red"))))

  (testing "selecting the whole highlight, markers included, works the same"
    (is (= ["=={green}word==" "word"]
           (run tf/apply-style "=={red}word==" "=={red}word==" "==" :bg "green")))))

(deftest apply-style-multi-line
  (let [{:keys [value]} (tf/apply-style "one\n\n two" 0 9 "==" :bg "red")]
    (is (= "=={red}one==\n\n =={red}two==" value))))

(deftest clear-formatting
  (is (= ["a word b" "word"] (run tf/clear-formatting "a **word** b" "word")))
  (is (= ["a word b" "word"] (run tf/clear-formatting "a =={red}**word**== b" "word")))
  (is (= ["plain bold red done" "plain bold red done"]
         (run tf/clear-formatting "plain **bold** =={red}red== ~~done~~" "plain **bold** =={red}red== ~~done~~")))
  (testing "underscores inside words survive"
    (is (= ["snake_case" "snake_case"] (run tf/clear-formatting "snake_case" "snake_case")))))

(deftest strip-underscores
  (is (= "a word b" (tf/strip-markup "a _word_ b")))
  (is (= "word" (tf/strip-markup "_word_")))
  (is (= "snake_case (x) y" (tf/strip-markup "snake_case (_x_) _y_"))))
