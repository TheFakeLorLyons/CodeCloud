(ns codecloud.presentation.definitions-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.definitions :as definitions]))

(def ^:private snapshot
  {:namespaces {"main.cpp" {:files [{:path "main.cpp"}]
                            :definitions [{:name "smoothed" :line 3}]}
                "board.cpp" {:files [{:path "board.cpp"}]
                             :definitions [{:name "Board::read" :line 7} {:name "Board::read" :line 12}]}
                "board.hpp" {:files [{:path "board.hpp"}]
                             :definitions [{:name "Board" :line 4}]}
                "disk.cpp" {:files [{:path "disk.cpp"}]
                            :definitions [{:name "Disk::read" :line 9} {:name "smoothed" :line 2}]}
                "app.core" {:files [{:path "src/app/core.clj"} {:path "src/app/core.cljs"}]
                            :definitions [{:name "render!" :line 5 :path "src/app/core.cljs"}]}}
   :edges [{:from "main.cpp" :to "board.cpp" :kind :implicit :uses {"Board::read" 2}}
           {:from "main.cpp" :to "board.hpp" :kind :include :uses {"Board" 1}}]})

(defn- places [found]
  (mapv (juxt :namespace-id :line) found))

(deftest names-find-their-definitions
  (testing "a call reaches the definition on the page the caller uses, every overload of it"
    (is (= [["board.cpp" 7] ["board.cpp" 12]] (places (definitions/choices snapshot "main.cpp" "read" 10)))))
  (testing "the page's own definition comes first, and other pages are left out when it holds one"
    (is (= [["main.cpp" 3]] (places (definitions/choices snapshot "main.cpp" "smoothed" 10)))))
  (testing "a qualified name matches by its last part"
    (is (= [["board.hpp" 4]] (places (definitions/choices snapshot "main.cpp" "Board" 10)))))
  (testing "a name the page uses from nowhere falls back to every shown page"
    (is (= [["board.cpp" 7] ["board.cpp" 12] ["disk.cpp" 9]] (places (definitions/choices snapshot "board.hpp" "read" 10))))
    (is (= [["board.cpp" 7]] (places (definitions/choices snapshot "board.hpp" "read" 1))) "up to the limit"))
  (testing "a definition keeps its own file on a page of several"
    (is (= "src/app/core.cljs" (:path (first (definitions/choices snapshot "main.cpp" "app/render!" 10))))))
  (testing "a name defined nowhere finds nothing"
    (is (= [] (definitions/choices snapshot "main.cpp" "missing" 10)))))

(def ^:private clojure-snapshot
  {:namespaces {"orchard.core" {:language :clojure :files [{:path "src/orchard/core.clj"}]
                                :aliases {"util" "orchard.util" "str" "clojure.string"}
                                :refers {"moisture" "orchard.soil/moisture" "dig" "orchard.soil/dig"}
                                :refer-all ["orchard.trees"]
                                :definitions [{:name "plant" :line 6 :end-line 7} {:name "join" :line 9 :end-line 10}]}
                "orchard.util" {:language :clojure :files [{:path "src/orchard/util.clj"}] :aliases {} :refers {} :refer-all []
                                :definitions [{:name "normalize" :line 7 :end-line 9} {:name "join" :line 12 :end-line 13}]}
                "orchard.soil" {:language :clojure :files [{:path "src/orchard/soil.clj"}] :aliases {} :refers {} :refer-all []
                                :definitions [{:name "moisture" :line 3 :end-line 4}]}
                "orchard.trees" {:language :clojure :files [{:path "src/orchard/trees.clj"}] :aliases {} :refers {} :refer-all []
                                 :definitions [{:name "prune" :line 5 :end-line 8}]}}
   :edges []})

(deftest clojure-names-resolve-through-their-namespace
  (testing "a name through an alias finds the definition in the aliased namespace, with its end"
    (is (= [{:namespace-id "orchard.util" :path "src/orchard/util.clj" :name "normalize" :line 7 :end-line 9}]
           (definitions/choices clojure-snapshot "orchard.core" "util/normalize" 10))))
  (testing "a namespace's full name works as its alias does"
    (is (= [["orchard.util" 12]] (places (definitions/choices clojure-snapshot "orchard.core" "orchard.util/join" 10)))))
  (testing "an unqualified name finds the page's own definition before any other of that name"
    (is (= [["orchard.core" 9]] (places (definitions/choices clojure-snapshot "orchard.core" "join" 10)))))
  (testing "a referred name finds the namespace it comes from"
    (is (= [["orchard.soil" 3]] (places (definitions/choices clojure-snapshot "orchard.core" "moisture" 10)))))
  (testing "a name from :refer :all finds the referred namespace's definition"
    (is (= [["orchard.trees" 5]] (places (definitions/choices clojure-snapshot "orchard.core" "prune" 10)))))
  (testing "names from libraries, referred names defined nowhere shown, and locals find nothing"
    (is (= [] (definitions/choices clojure-snapshot "orchard.core" "str/join" 10)))
    (is (= [] (definitions/choices clojure-snapshot "orchard.core" "dig" 10)))
    (is (= [] (definitions/choices clojure-snapshot "orchard.core" "normalize" 10)) "no match by name alone")
    (is (= [] (definitions/choices clojure-snapshot "orchard.core" "Math/abs" 10)))))

(deftest a-line-names-the-definition-holding-it
  (let [nested {:namespaces {"orchard.core" {:files [{:path "src/orchard/core.clj"} {:path "src/orchard/core.cljs"}]
                                             :definitions [{:name "plant" :line 6 :end-line 9}
                                                           {:name "helper" :line 7 :end-line 8}
                                                           {:name "grow" :line 12 :end-line 14}
                                                           {:name "water" :line 16}
                                                           {:name "render!" :line 5 :end-line 6 :path "src/orchard/core.cljs"}]}}}
        named (fn [path line] (:name (definitions/enclosing-definition nested "orchard.core" path line)))]
    (testing "the innermost definition whose lines hold the line names it"
      (is (= "plant" (named "src/orchard/core.clj" 6)))
      (is (= "helper" (named "src/orchard/core.clj" 8)))
      (is (= "plant" (named "src/orchard/core.clj" 9))))
    (testing "a line between definitions belongs to none"
      (is (nil? (named "src/orchard/core.clj" 10))))
    (testing "a definition whose end is not known holds its first line alone"
      (is (= "water" (named "src/orchard/core.clj" 16)))
      (is (nil? (named "src/orchard/core.clj" 17))))
    (testing "a definition holds lines of its own file"
      (is (= "render!" (named "src/orchard/core.cljs" 6)))
      (is (= "plant" (named "src/orchard/core.clj" 6))))))
