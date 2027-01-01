(ns codecloud.presentation.inspection-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.inspection :as inspection]))

(def ^:private token-lines
  (highlight/tokenize-lines :clojure
                            ["(ns orchard.core"
                             "  (:require [orchard.util :as util]))"
                             ""
                             "(defn plant [x]"
                             "  (util/normalize {:depth 3 :soil (soil x)} \"loam\" #_ignored 7))"]))

(def ^:private defined #{"util/normalize" "plant"})

(defn- summary [lights]
  (mapv (juxt :line :start :text :style) lights))

(defn- lit-at [position & {:keys [lisp?] :or {lisp? true}}]
  (summary (inspection/lights token-lines position {:defined? defined :language-id (if lisp? :clojure :javascript)})))

(defn- lit-in [line column]
  (summary (inspection/lights (highlight/tokenize-lines :clojure [line]) [0 column] {:defined? #{} :language-id :clojure})))

(deftest a-name-is-read-with-what-it-is-reached-through
  (doseq [[before token-text expected] [["  level." "draw" "level.draw"]
                                        ["Board::" "read" "Board::read"]
                                        ["board->" "read" "board->read"]
                                        ["maze?.exit." "open" "maze?.exit.open"]
                                        ["found()." "draw" ".draw"]
                                        ["found().maze." "draw" ".maze.draw"]
                                        ["from ." "level" ".level"]
                                        ["print(" "level" "level"]
                                        ["[..." "level" "level"]]]
    (is (= expected (inspection/written-name [[[:text before] [:text token-text] [:text "()"]]]
                                             {:line 0 :start (count before) :text token-text}))
        before)))

(deftest a-name-that-is-not-marked-is-read-as-a-word
  (is (= "soil" (inspection/word-at token-lines [4 36] :clojure)))
  (is (nil? (inspection/word-at token-lines [4 26] :clojure)) "a number isn't one"))

(deftest a-marked-name-is-read-with-its-mark
  (let [name-at (fn [language-id lines line column]
                  (when-let [{:keys [name start end text]} (inspection/name-at (highlight/tokenize-lines language-id lines)
                                                                               [line column] language-id)]
                    [name start end text]))]
    (is (= ["step'" 1 6 "step'"] (name-at :clojure ["(step' x)"] 0 2)) "a Clojure name may hold a quote")
    (is (= ["step" 7 11 "step"] (name-at :clojure ["(run #'step 'x)"] 0 8)) "but begins with none")
    (is (= [".cell" 12 16 "cell"] (name-at :html ["<p class=\"a cell\">carve</p>"] 0 13)) "one class of several")
    (is (nil? (name-at :html ["<p class=\"a cell\">carve</p>"] 0 20)) "a page's words name nothing")
    (is (= ["carve" 0 5 "carve"] (name-at :html ["<script>" "carve();" "</script>"] 1 2)) "but its scripts' do")
    (is (= ["tokens.$ink" 16 20 "$ink"] (name-at :css [".a{color:tokens.$ink}"] 0 17)) "with its namespace")
    (is (= ["SEED" 8 12 "SEED"] (name-at :shell ["echo \"${SEED}\""] 0 8)))))

(deftest pointing-finds-the-character-under-the-pointer
  (testing "a screen column lands on the character drawn across it, tabs reaching their stops"
    (is (= 0 (inspection/character-at-visual "\tx" 2 4)))
    (is (= 0 (inspection/character-at-visual "\tx" 3 4)) "the tab spans columns 0 to 3")
    (is (= 1 (inspection/character-at-visual "\tx" 4 4)))
    (is (= 2 (inspection/character-at-visual "ab" 9 4)) "past the end, the line's length"))
  (testing "the token holding a position comes with its place"
    (is (= {:line 3 :index 1 :start 1 :end 5 :kind :special :text "defn"}
           (inspection/token-at token-lines [3 3])))
    (is (nil? (inspection/token-at token-lines [2 0])) "an empty line holds no token")))

(deftest names-glow-gold-when-the-cloud-defines-them
  (is (= [[4 3 "util/normalize" :gold]] (lit-at [4 5])))
  (is (= [[3 6 "plant" :gold]] (lit-at [3 6])) "the name a def form defines")
  (testing "a name defined on no page shown, as a library's or a local, is drawn stronger instead"
    (is (= [[4 35 "soil" :vivid]] (lit-at [4 37])))
    (is (= [[3 1 "defn" :vivid]] (lit-at [3 2])))))

(deftest brackets-glow-with-their-partners
  (is (= [[3 0 "(" :bracket] [4 63 ")" :bracket]] (lit-at [3 0])) "an opening bracket finds its partner lines below")
  (is (= [[4 42 "}" :bracket] [4 18 "{" :bracket]] (lit-at [4 42])) "a closing bracket finds its partner before it")
  (testing "brackets of every language glow in pairs"
    (is (= [[3 12 "[" :bracket] [3 14 "]" :bracket]] (lit-at [3 12] :lisp? false)))))

(deftest keywords-light-the-forms-they-name
  (is (= [[4 19 ":depth" :vivid] [4 26 "3" :vivid]] (lit-at [4 20])))
  (is (= [[4 28 ":soil" :vivid] [4 34 "(" :vivid] [4 35 "soil" :vivid] [4 40 "x" :vivid] [4 41 ")" :vivid]]
         (lit-at [4 30]))
      "a value that is a collection lights whole")
  (is (= [[1 26 ":as" :vivid] [1 30 "util" :vivid]] (lit-at [1 27])))
  (is (= [[0 16 ":exclude" :vivid] [0 25 "[" :vivid] [0 26 "map" :vivid] [0 29 "]" :vivid]]
         (lit-in "(:refer-clojure :exclude [map])" 18)))
  (testing "a keyword at the end of its collection lights alone"
    (is (= [[0 6 ":last" :vivid]] (lit-in "{:a 1 :last}" 8)))))

(deftest literals-light-the-collection-holding-them
  (testing "a value lights the brackets around it and the name of the call it feeds"
    (is (= [[4 44 "\"loam\"" :vivid] [4 2 "(" :enclosing] [4 62 ")" :enclosing] [4 3 "util/normalize" :vivid]]
           (lit-at [4 48]))))
  (testing "a value in a map lights the map's braces, which head no call"
    (is (= [[4 26 "3" :vivid] [4 18 "{" :enclosing] [4 42 "}" :enclosing]] (lit-at [4 26]))))
  (testing "outside a Lisp, a literal lights nothing"
    (is (= [] (lit-at [4 48] :lisp? false)))))

(deftest discarded-forms-are-passed
  (is (= [[0 1 ":k" :vivid] [0 15 "2" :vivid]] (lit-in "{:k #_(skip 1) 2}" 2))))

(deftest reader-marks-light-the-forms-they-mark
  (is (= [[0 6 "'" :vivid] [0 7 "[" :vivid] [0 8 "a" :vivid] [0 10 "bc" :vivid] [0 12 "]" :vivid]]
         (lit-in "(list '[a bc])" 6))))

(deftest spaces-and-comments-light-nothing
  (is (= [] (lit-at [4 1])))
  (is (= [] (lit-in "; a note" 3))))
