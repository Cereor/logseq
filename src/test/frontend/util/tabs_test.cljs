(ns frontend.util.tabs-test
  (:require [cljs.test :refer [deftest is testing]]
            [frontend.util.tabs :as tabs]))

(defn- page [name] {:to :page :path-params {:name name}})
(def ^:private home {:to :home})
(defn- wb [name] {:to :whiteboard :path-params {:name name}})

(defn- names
  "Short description of the tab list: route names, active marked with *."
  [state]
  (mapv (fn [{:keys [id route pinned?]}]
          (str (when (= id (:active state)) "*")
               (when pinned? "^")
               (or (get-in route [:path-params :name]) (name (:to route)))))
        (:tabs state)))

(defn- three-tabs []
  (-> (tabs/initial "a" (page "one"))
      (tabs/add-tab (tabs/new-tab "b" (page "two")) {})
      (tabs/add-tab (tabs/new-tab "c" (wb "board")) {})))

(deftest route
  (is (= {:to :page :path-params {:name "x"}}
         (tabs/route {:data {:name :page} :path-params {:name "x"} :query-params {}})))
  (testing "one-shot query params are dropped"
    (is (= {:to :whiteboard :path-params {:name "b"}}
           (tabs/route {:data {:name :whiteboard} :path-params {:name "b"}
                        :query-params {:block-id "123" :anchor "x"}}))))
  (is (nil? (tabs/route {}))))

(deftest same-route
  (is (tabs/same-route? (page "Foo") (page "foo")))
  (is (tabs/same-route? (assoc (page "a") :query-params {:x 1}) (page "a")))
  (is (not (tabs/same-route? (page "a") (wb "a"))))
  (is (not (tabs/same-route? nil (page "a")))))

(deftest navigate-and-history
  (let [s (-> (tabs/initial "a" home)
              (tabs/navigate (page "one"))
              (tabs/navigate (page "two")))]
    (is (= ["*two"] (names s)))
    (testing "back and forward stay inside the tab"
      (let [[s r] (tabs/back s)]
        (is (= (page "one") r))
        (let [[s r] (tabs/back s)]
          (is (= home r))
          (is (nil? (tabs/back s)))
          (let [[s r] (tabs/forward s)]
            (is (= (page "one") r))
            (is (= (page "one") (:route (tabs/active-tab s))))))))
    (testing "a new visit drops the forward stack"
      (let [[s _] (tabs/back s)
            s (tabs/navigate s (page "three"))]
        (is (nil? (tabs/forward s)))))
    (testing "re-visiting the same route does not grow history"
      (is (= 2 (count (:back (tabs/active-tab (tabs/navigate s (page "TWO")))))))))
  (testing "history is capped"
    (let [s (reduce #(tabs/navigate %1 (page (str %2))) (tabs/initial "a" home) (range 200))]
      (is (= tabs/max-history (count (:back (tabs/active-tab s))))))))

(deftest histories-are-per-tab
  (let [s (-> (three-tabs)
              (tabs/navigate (page "one-b"))
              (tabs/activate "b"))]
    (is (nil? (tabs/back s)))
    (is (= (page "one") (second (tabs/back (tabs/activate s "a")))))))

(deftest visit-pinned
  (let [s (-> (three-tabs) (tabs/toggle-pin "a"))]
    (testing "a pinned tab keeps its page and the visit opens a new tab beside it"
      (let [s (tabs/visit s (page "elsewhere") "n")]
        (is (= ["^one" "*elsewhere" "two" "board"] (names s)))))
    (testing "staying on the same page keeps the pinned tab"
      (is (= ["*^one" "two" "board"] (names (tabs/visit s (page "one") "n"))))
      (is (= 1 (count (:tabs (tabs/visit (tabs/initial "a" (page "one")) (page "ONE") "n"))))))))

(deftest add-tab-placement
  (let [s (-> (three-tabs)
              (tabs/add-tab (tabs/new-tab "x" (page "x") :opener "a") {})
              (tabs/add-tab (tabs/new-tab "y" (page "y") :opener "a") {}))]
    (testing "background tabs line up after their opener, in opening order"
      (is (= ["*one" "x" "y" "two" "board"] (names s)))))
  (testing "unpinned tabs never go into the pinned group"
    (let [s (-> (three-tabs)
                (tabs/toggle-pin "a")
                (tabs/toggle-pin "b")
                (tabs/add-tab (tabs/new-tab "x" (page "x")) {:after "a"}))]
      (is (= ["*^one" "^two" "x" "board"] (names s))))))

(deftest close-tab
  (testing "closing the active tab activates its right neighbour"
    (is (= ["one" "*board"] (names (tabs/close-tab (tabs/activate (three-tabs) "b") "b")))))
  (testing "or the left one at the end"
    (is (= ["one" "*two"] (names (tabs/close-tab (tabs/activate (three-tabs) "c") "c")))))
  (testing "closing an inactive tab keeps the active one"
    (is (= ["*one" "board"] (names (tabs/close-tab (three-tabs) "b")))))
  (testing "the last tab stays"
    (is (= ["*one"] (names (tabs/close-tab (tabs/initial "a" (page "one")) "a")))))
  (testing "closed tabs can be reopened"
    (let [s (tabs/close-tab (three-tabs) "b")
          s (tabs/reopen-closed s "r")]
      (is (= ["one" "*two" "board"] (names s)))
      (is (nil? (tabs/reopen-closed (assoc s :closed []) "z"))))))

(deftest close-others-and-right
  (let [s (-> (three-tabs) (tabs/toggle-pin "c"))]
    (testing "pinned tabs survive"
      (is (= ["^board" "*one"] (names (tabs/close-others s "a")))))
    (testing "close to the right"
      (is (= ["^board" "*one"] (names (tabs/close-to-right s "a"))))
      (is (= ["^board" "*one" "two"] (names (tabs/close-to-right s "b")))))
    (testing "the active tab moves to the kept one when it was closed"
      (is (= ["^board" "*two"] (names (tabs/close-others (tabs/activate s "a") "b")))))))

(deftest pin-and-move
  (let [s (three-tabs)]
    (is (= ["^board" "*one" "two"] (names (tabs/toggle-pin s "c"))))
    (testing "unpinning leaves the tab first in the unpinned group"
      (is (= ["board" "*one" "two"] (names (tabs/toggle-pin (tabs/toggle-pin s "c") "c")))))
    (is (= ["two" "*one" "board"] (names (tabs/move-tab s "a" 2))))
    (is (= ["board" "*one" "two"] (names (tabs/move-tab s "c" 0))))
    (testing "an unpinned tab cannot be dragged into the pinned group"
      (is (= ["^board" "two" "*one"] (names (tabs/move-tab (tabs/toggle-pin s "c") "b" 0)))))))

(deftest cycle-and-nth
  (let [s (three-tabs)]
    (is (= "b" (tabs/cycle-id s 1)))
    (is (= "c" (tabs/cycle-id s -1)))
    (is (= "b" (tabs/nth-id s 2)))
    (is (= "c" (tabs/nth-id s 9)))
    (is (nil? (tabs/nth-id s 5)))))

(deftest rename-and-drop-page
  (let [s (-> (three-tabs)
              (tabs/navigate (page "Old"))
              (tabs/activate "b")
              (tabs/navigate (page "keep")))]
    (testing "renames reach tabs and histories"
      (let [s (tabs/rename-page s "old" "new")]
        (is (= ["new" "*keep" "board"] (names s)))))
    (testing "a deleted page closes inactive tabs on it and leaves no history"
      (let [s (tabs/drop-page (tabs/activate s "b") "two")]
        (is (= ["Old" "*keep" "board"] (names s)))
        (is (= [] (:back (tabs/active-tab s))))))))

(deftest storage-round-trip
  (let [s (-> (three-tabs) (tabs/navigate (page "x")) (tabs/toggle-pin "c"))]
    (is (= (tabs/->storage s) (tabs/->storage (tabs/<-storage (tabs/->storage s))))))
  (testing "malformed data is dropped"
    (is (nil? (tabs/<-storage {:tabs [{:id 1}]})))
    (is (nil? (tabs/<-storage "garbage")))
    (is (= "a" (:active (tabs/<-storage {:tabs [{:id "a" :route home}] :active "zz"}))))))
