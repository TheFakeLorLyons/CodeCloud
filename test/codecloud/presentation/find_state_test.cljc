(ns codecloud.presentation.find-state-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.find-state :as find-state]))

(defn- find-of
  "The find for `query`, with `switches` such as :case? true."
  [query & {:as switches}]
  (merge find-state/initial {:query query} switches))

(defn- spans
  "Each match of `find` in `lines` as [from to]."
  [lines find-session language]
  (mapv (juxt :from :to) (find-state/matches lines find-session language)))

(def ^:private seed-text "(def seed 2)\n(Seed seed)")
(def ^:private seed-lines (editing-state/text-lines seed-text))
(def ^:private sizes-lines ["(def width 40)" "(def height 30)"])
(def ^:private sizes-pattern "\\(def (\\w+) (\\d+)\\)")

(deftest queries-match-as-an-editor-finds
  (testing "a query matches either case unless told otherwise"
    (is (= [[[0 5] [0 9]] [[1 1] [1 5]] [[1 6] [1 10]]] (spans seed-lines (find-of "seed") :clojure)))
    (is (= [[[1 1] [1 5]]] (spans seed-lines (find-of "Seed" :case? true) :clojure))))
  (testing "an empty query matches nothing and is no mistake"
    (is (= [] (spans seed-lines (find-of "") :clojure)))
    (is (not (find-state/invalid? (find-of "" :regex? true)))))
  (testing "without regular expressions, every character matches itself"
    (is (= [[[0 0] [0 4]] [[1 0] [1 4]]] (spans sizes-lines (find-of "(def") :clojure)))
    (is (not (find-state/invalid? (find-of "(def")))))
  (testing "a query that reads as no regular expression says so and matches nothing"
    (is (find-state/invalid? (find-of "(def" :regex? true)))
    (is (= [] (spans sizes-lines (find-of "(def" :regex? true) :clojure)))))

(deftest whole-words-follow-the-language
  (let [line ["(seed seed-bank reseed seed?)"]]
    (testing "Lisp names hold dashes and question marks, so only the bare name is whole"
      (is (= [[[0 1] [0 5]]] (spans line (find-of "seed" :word? true) :clojure))))
    (testing "other languages end words at punctuation"
      (is (= [[[0 1] [0 5]] [[0 6] [0 10]] [[0 23] [0 27]]] (spans line (find-of "seed" :word? true) :python))))
    (testing "without whole words, a match may sit inside a word"
      (is (= 4 (count (find-state/matches line (find-of "seed") :clojure)))))))

(deftest regular-expressions-capture-and-match-nothing-safely
  (testing "each match keeps what its groups captured"
    (is (= [["(def width 40)" "width" "40"] ["(def height 30)" "height" "30"]]
           (mapv :groups (find-state/matches sizes-lines (find-of sizes-pattern :regex? true) :clojure)))))
  (testing "matches of no characters step on, once at each place"
    (is (= [[[0 0] [0 0]] [[1 0] [1 0]] [[2 0] [2 0]]] (spans ["ab" "" "cd"] (find-of "^" :regex? true) :clojure)))
    (is (= [[[0 0] [0 0]] [[0 1] [0 1]] [[0 2] [0 2]]] (spans ["ab"] (find-of "x*" :regex? true) :clojure))))
  (testing "matching stops after a few thousand"
    (is (= 5000 (count (find-state/matches [(apply str (repeat 6000 "a"))] (find-of "a") :python))))))

(deftest matches-are-remembered-while-the-text-and-query-stay
  (let [cache (atom nil)
        buffer {:lines seed-lines :language :clojure}
        found (find-state/remembered-matches cache buffer (find-of "seed"))]
    (is (= 3 (count found)))
    (is (identical? found (find-state/remembered-matches cache buffer (find-of "seed" :replacement "bud")))
        "a new replacement leaves the matches as they were found")
    (is (= 2 (count (find-state/remembered-matches cache buffer (find-of "seed" :case? true)))) "a switch finds again")
    (is (= 1 (count (find-state/remembered-matches cache (assoc buffer :lines ["(seed)"]) (find-of "seed" :case? true))))
        "and so do new lines")))

(deftest steps-go-round-the-matches
  (let [found (find-state/matches seed-lines (find-of "seed") :clojure)
        [first-match second-match third-match] found
        selecting (fn [{:keys [from to]}] (editing-state/select-range (editing-state/buffer seed-text) from to))
        caret-at (fn [position] (editing-state/place (editing-state/buffer seed-text) position false))]
    (testing "the selected match is the current one"
      (is (= 1 (find-state/current-index found (selecting second-match))))
      (is (nil? (find-state/current-index found (caret-at [1 1])))))
    (testing "from a match, a step reaches its neighbor, going round at either end"
      (is (= third-match (find-state/stepped found (selecting second-match) :next)))
      (is (= first-match (find-state/stepped found (selecting second-match) :previous)))
      (is (= first-match (find-state/stepped found (selecting third-match) :next)))
      (is (= third-match (find-state/stepped found (selecting first-match) :previous))))
    (testing "from the caret, a step reaches the nearest match that way"
      (is (= third-match (find-state/stepped found (caret-at [1 3]) :next)))
      (is (= second-match (find-state/stepped found (caret-at [1 3]) :previous)))
      (is (= first-match (find-state/stepped found (caret-at [0 0]) :next)))
      (is (= third-match (find-state/stepped found (caret-at [0 0]) :previous))))
    (testing "with no matches there is nowhere to go"
      (is (nil? (find-state/stepped [] (caret-at [0 0]) :next)))
      (is (nil? (find-state/following [] [0 0]))))))

(deftest replacements-take-groups-and-escapes
  (let [match {:groups ["(def width 40)" "width" "40"]}
        replaced (fn [replacement] (find-state/replacement-text {:replacement replacement :regex? true} match))]
    (testing "without regular expressions, the replacement is taken as written"
      (is (= "$1 and \\n" (find-state/replacement-text {:replacement "$1 and \\n" :regex? false} match))))
    (testing "with them, $1 to $9 take the groups and $& the whole match"
      (is (= "(def width (* 2 40))" (replaced "(def $1 (* 2 $2))")))
      (is (= "(def width 40)!" (replaced "$&!"))))
    (testing "$$ writes a dollar sign, and a group that is not there stays as written"
      (is (= "$1" (replaced "$$1")))
      (is (= "$9" (replaced "$9"))))
    (testing "escapes write a new line, a tab, and a backslash"
      (is (= "a\nb\tc\\d" (replaced "a\\nb\\tc\\\\d"))))))

(deftest replacing-one-match-and-every-match
  (let [find-session (find-of "seed" :replacement "bud")
        found (find-state/matches seed-lines find-session :clojure)
        caret-at (fn [position] (editing-state/place (editing-state/buffer seed-text) position false))]
    (testing "one replacement leaves the caret after the new text"
      (let [replaced (find-state/replaced-match (caret-at [0 0]) find-session (second found))]
        (is (= ["(def seed 2)" "(bud seed)"] (:lines replaced)))
        (is (= [1 4] (:caret replaced)))))
    (testing "replacing every match is one change that undo takes back whole"
      (let [replaced (find-state/replaced-all (caret-at [0 2]) find-session found)
            undone (editing-state/undo replaced)]
        (is (= ["(def bud 2)" "(bud bud)"] (:lines replaced)))
        (is (= :replace-all (get-in replaced [:last-change :kind])))
        (is (= seed-lines (:lines undone)))
        (is (empty? (:undo undone)))))
    (testing "the caret stays with its text, or lands after the new text inside a match"
      (is (= [0 2] (:caret (find-state/replaced-all (caret-at [0 2]) find-session found))))
      (is (= [0 8] (:caret (find-state/replaced-all (caret-at [0 7]) find-session found))))
      (is (= [1 8] (:caret (find-state/replaced-all (caret-at [1 10]) find-session found)))))
    (testing "nothing to replace leaves the buffer as it was"
      (let [untouched (caret-at [0 2])]
        (is (identical? untouched (find-state/replaced-all untouched find-session [])))))
    (testing "groups and new lines in the replacement reach the text"
      (let [doubling (find-of sizes-pattern :regex? true :replacement "(def $1 (* 2 $2))")
            sizes (editing-state/buffer "(def width 40)\n(def height 30)")]
        (is (= ["(def width (* 2 40))" "(def height (* 2 30))"]
               (:lines (find-state/replaced-all sizes doubling (find-state/matches (:lines sizes) doubling :clojure))))))
      (let [splitting (find-of "," :regex? true :replacement "\\n")
            listed (editing-state/buffer "a,b,c")]
        (is (= ["a" "b" "c"]
               (:lines (find-state/replaced-all listed splitting (find-state/matches (:lines listed) splitting :python)))))))))
