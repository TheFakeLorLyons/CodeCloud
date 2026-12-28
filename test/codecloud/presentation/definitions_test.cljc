(ns codecloud.presentation.definitions-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.languages :as languages]
            [codecloud.model.snapshot :as snapshot]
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
  (testing "a definition on a page this one never reaches is only a distant choice"
    (is (= [] (definitions/choices snapshot "board.hpp" "read" 10)))
    (is (= [["board.cpp" 7] ["board.cpp" 12] ["disk.cpp" 9]] (places (definitions/distant-choices snapshot "board.hpp" "read" 10))))
    (is (= [["board.cpp" 7]] (places (definitions/distant-choices snapshot "board.hpp" "read" 1))) "up to the limit"))
  (testing "a definition keeps its own file on a page of several"
    (is (= "src/app/core.cljs" (:path (first (definitions/distant-choices snapshot "main.cpp" "app/render!" 10))))))
  (testing "a name defined nowhere finds nothing"
    (is (= [] (definitions/choices snapshot "main.cpp" "missing" 10)))
    (is (= [] (definitions/distant-choices snapshot "main.cpp" "missing" 10)))))

(deftest distant-choices-put-the-page's-own-language-first
  (let [mixed {:namespaces {"a.js" {:language :javascript :definitions [{:name "draw" :line 1}]}
                            "b.py" {:language :python :definitions [{:name "draw" :line 2} {:name "Level.draw" :line 3}]}
                            "play.py" {:language :python :definitions [] :outside-names #{"np" "sleep"}}}
               :edges []}
        distant (fn [written] (places (definitions/distant-choices mixed "play.py" written 10)))]
    (is (= [["b.py" 2] ["a.js" 1]] (distant "draw")) "a bare name means no method in Python")
    (is (= [["b.py" 2] ["b.py" 3] ["a.js" 1]] (distant "level.draw")))
    (testing "a name an import takes from outside the cloud is nothing here"
      (is (= [] (distant "np.draw")))
      (is (= [] (distant "sleep"))))))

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

(defn- snapshot-of
  "`texts` is {path text}."
  [texts]
  (snapshot/build-snapshot (mapv (fn [[path text]] (languages/analyze-file path text {})) texts)
                           {:id :working-tree :label "Working tree" :time 1}))

(defn- found-from
  "[[page name line]], through the page and its imports alone."
  [snapshot page-id written]
  (mapv (juxt :namespace-id :name :line) (definitions/exact-choices snapshot page-id written 10)))

(deftest python-names-resolve-through-imports
  (let [maze (snapshot-of {"maze/__init__.py" "from .level import Level, carve as dig\n"
                           "maze/level.py" "width = 9\n\nclass Level:\n    def draw(self):\n        pass\n\ndef carve():\n    pass\n"
                           "maze/art.py" "def draw():\n    pass\n"
                           "play.py" (str "import numpy as np\nimport maze.art\nfrom maze import Level, dig\nfrom maze import level as floor\n"
                                          "def start(width):\n    Level().draw()\n")
                           "tour.py" "from maze.level import *\n"})]
    (testing "a page that only passes a name on is followed to the page defining it"
      (is (= [["maze/level.py" "Level" 3]] (found-from maze "play.py" "Level")))
      (is (= [["maze/level.py" "carve" 7]] (found-from maze "play.py" "dig")) "under the name it was given"))
    (testing "a name is found on the module or class it is reached through"
      (is (= [["maze/art.py" "draw" 1]] (found-from maze "play.py" "maze.art.draw")))
      (is (= [["maze/level.py" "carve" 7]] (found-from maze "play.py" "floor.carve")))
      (is (= [["maze/level.py" "Level.draw" 4]] (found-from maze "play.py" "Level.draw"))))
    (testing "a module's own name finds its page"
      (is (= [["maze/level.py" "level.py" 1]] (found-from maze "play.py" "floor"))))
    (testing "a star import brings in every name"
      (is (= [["maze/level.py" "Level" 3]] (found-from maze "tour.py" "Level"))))
    (testing "locals, libraries, and members of unnamed values stay open"
      (doseq [written ["width" "draw" ".draw" "np.zeros" "floor.missing"]]
        (is (= [] (found-from maze "play.py" written)) written)))
    (testing "an open name can still be matched by name on the pages imported"
      (is (= #{"maze/art.py" "maze/level.py"} (set (map :namespace-id (definitions/choices maze "play.py" ".draw" 10))))))
    (testing "but not on a library's name"
      (is (= [] (definitions/choices maze "play.py" "np.draw" 10))))
    (testing "the dots of a spread or a chain, which the pointer can rest on, find nothing"
      (doseq [dots ["." ".."]]
        (is (= [] (definitions/choices maze "play.py" dots 10)))
        (is (= [] (definitions/distant-choices maze "play.py" dots 10)))))))

(deftest script-names-resolve-through-imports
  (let [maze (snapshot-of {"level.js" "export class Level {\n  draw() {}\n}\nexport function carve() {}\nexport default Level;\n"
                           "art.js" "export default function Art() {}\nexport function draw() {}\n"
                           "play.js" (str "import Art, { draw as sketch } from \"./art.js\";\nimport * as levels from \"./level.js\";\n"
                                          "const { carve } = require(\"./level.js\");\n")
                           "index.js" (str "export { carve as dig, default as Stage } from \"./level.js\";\n"
                                           "export * from \"./art.js\";\nexport * as levels from \"./level.js\";\n")
                           "tour.js" "import { dig, draw, Stage, levels } from \"./index.js\";\nimport Floor from \"./level.js\";\n"
                           "loop.js" "import { spin } from \"./pool.js\";\n"
                           "pool.js" "export { spin } from \"./loop.js\";\n"})]
    (doseq [[written expected] {"sketch" ["art.js" "draw" 2]
                                "Art" ["art.js" "Art" 1]
                                "levels.Level" ["level.js" "Level" 1]
                                "levels.Level.draw" ["level.js" "Level.draw" 2]
                                "carve" ["level.js" "carve" 4]}]
      (is (= [expected] (found-from maze "play.js" written)) written))
    (testing "an index that passes names on is followed to the pages defining them"
      (doseq [[written expected] {"dig" ["level.js" "carve" 4]
                                  "draw" ["art.js" "draw" 2]
                                  "levels.carve" ["level.js" "carve" 4]
                                  "Stage" ["level.js" "Level" 1]}]
        (is (= [expected] (found-from maze "tour.js" written)) written)))
    (testing "a default import may be given any name"
      (is (= [["level.js" "Level" 1]] (found-from maze "tour.js" "Floor"))))
    (testing "pages that pass a name round in a circle define nothing"
      (is (= [] (found-from maze "loop.js" "spin"))))))

(deftest sourced-names-resolve-through-every-page-in-scope
  (testing "a sourced script brings in its functions and those it sources in turn"
    (let [scripts (snapshot-of {"run.sh" "source lib/maze.sh\ncarve\n"
                                "lib/maze.sh" "source ./rng.sh\ncarve() {\n  roll\n}\n"
                                "lib/rng.sh" "roll() {\n  echo 4\n}\n"
                                "other.sh" "roll() {\n  echo 5\n}\n"})]
      (is (= [["lib/maze.sh" "carve" 2]] (found-from scripts "run.sh" "carve")))
      (is (= [["lib/rng.sh" "roll" 1]] (found-from scripts "run.sh" "roll")))))
  (testing "an included header reaches the source beside it"
    (let [board {:namespaces {"main.cpp" {:files [{:path "main.cpp"}] :imported-pages ["board.hpp"] :definitions []}
                              "board.hpp" {:files [{:path "board.hpp" :companion "board.cpp"}] :imported-pages []
                                           :definitions [{:name "Board" :line 4}]}
                              "board.cpp" {:files [{:path "board.cpp"}] :imported-pages ["board.hpp"]
                                           :definitions [{:name "Board::read" :line 7} {:name "smoothed" :line 20}]}}}]
      (is (= [["board.hpp" "Board" 4]] (found-from board "main.cpp" "Board")))
      (is (= [["board.cpp" "smoothed" 20]] (found-from board "main.cpp" "smoothed")))
      (is (= [["board.cpp" "Board::read" 7]] (found-from board "main.cpp" "Board::read"))))))

(deftest marked-names-resolve-through-sheets-and-pages
  (let [read-as (fn [path & lines] (languages/analyze-file path (apply str (interpose "\n" lines)) {}))
        built (snapshot/build-snapshot
               [(read-as "index.html" "<link rel=\"stylesheet\" href=\"main.css\">" "<script src=\"start.js\"></script>"
                         "<p class=\"map\" id=\"level\"></p>" "<script>start(); found().map();</script>")
                (read-as "main.css" "@import \"base.css\";" "#level { color: var(--ink); }")
                (read-as "base.css" ":root { --ink: #222; }" ".map { margin: 0; }")
                (read-as "start.js" "function start() {}")
                (read-as "other.js" "found().map();")
                (read-as "_tokens.scss" "$ink: #222;")
                (read-as "_index.scss" "@forward \"tokens\";")
                (read-as "main.scss" "@use \"index\" as own;" "@use \"sass:math\";" ".map { color: own.$ink; width: math.div(1, 2); }")]
               {})
        found (fn [page-id written] (places (definitions/choices built page-id written 10)))]
    (is (= [["base.css" 2]] (found "index.html" ".map")) "through a sheet that imports another")
    (is (= [["index.html" 3]] (found "index.html" "#level")))
    (is (= [["start.js" 1]] (found "index.html" "start")))
    (is (= [["base.css" 1]] (found "main.css" "--ink")))
    (is (= [["_tokens.scss" 1]] (found "main.scss" "own.$ink")) "through a namespace and a sheet that forwards")
    (is (= [] (found "main.scss" "math.div")))
    (is (= [] (found "other.js" ".map") (definitions/distant-choices built "other.js" ".map" 10)) "a member is no class")))

(deftest a-place-names-the-definition-declared-there
  (let [snapshot {:namespaces {"level.py" {:files [{:path "level.py"}]
                                           :definitions [{:name "Level.draw" :line 4 :end-line 9}]}}}
        at (fn [line written] (:name (definitions/definition-at snapshot {:namespace-id "level.py" :path "level.py" :line line} written)))]
    (is (= "Level.draw" (at 5 "level.draw")) "though a decorator starts it a line earlier")
    (is (nil? (at 6 "width")) "a local declared inside it is not the definition")
    (is (nil? (at 20 "draw")))))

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
