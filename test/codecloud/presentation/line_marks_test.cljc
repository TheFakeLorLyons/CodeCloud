(ns codecloud.presentation.line-marks-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.source :as source]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.palette :as palette]))

(def ^:private committed
  ["(ns app.core)"
   "(def unused 1)"
   "(def port 8080)"
   "(start)"
   "(stop)"])

(def ^:private edited
  "`committed` with a line removed, one changed, one added after it, and
  one added at the end."
  ["(ns app.core)"
   "(def port 8081)"
   "(def host \"localhost\")"
   "(start)"
   "(stop)"
   "(restart)"])

(defn- shown
  "[[text number marks]]."
  [view]
  (mapv (fn [row]
          [(line-marks/row-text committed edited row)
           (:number row)
           (select-keys row line-marks/mark-keys)])
        (line-marks/rows committed edited view)))

(deftest the-file-as-it-is-marks-added-and-changed-lines
  (is (= [["(ns app.core)" 1 {}]
          ["(def port 8081)" 2 {:change :changed :change-span [13 14] :gap-before :removed}]
          ["(def host \"localhost\")" 3 {:change :added}]
          ["(start)" 4 {}]
          ["(stop)" 5 {}]
          ["(restart)" 6 {:change :added}]]
         (shown :current))
      "a removed line leaves a seam above the line after it"))

(deftest the-file-as-committed-brings-removed-lines-back
  (is (= [["(ns app.core)" 1 {}]
          ["(def unused 1)" 2 {:change :removed}]
          ["(def port 8080)" 3 {:change :changed :change-span [13 14]}]
          ["(start)" 4 {:gap-before :added}]
          ["(stop)" 5 {:gap-after :added}]]
         (shown :committed))
      "changed lines show as they were, and added lines leave seams, at the end below the last line")
  (testing "with the new code kept, each stretch shows its old lines and then its new ones"
    (is (= [["(ns app.core)" 1 {}]
            ["(def unused 1)" 2 {:change :removed}]
            ["(def port 8080)" 3 {:change :changed :change-span [13 14]}]
            ["(def port 8081)" nil {:change :changed :change-span [13 14] :mark "+"}]
            ["(def host \"localhost\")" nil {:change :added :mark "+"}]
            ["(start)" 4 {}]
            ["(stop)" 5 {}]
            ["(restart)" nil {:change :added :mark "+"}]]
           (shown :committed-and-new))
        "numbers count the committed file, and a new line shows a plus")))

(deftest a-change-made-already-shows-its-old-lines-over-the-new
  (is (= [["(ns app.core)" 1 nil]
          ["(def unused 1)" nil :removed] ["(def port 8080)" nil :changed] ["(def port 8081)" 2 :changed] ["(def host \"localhost\")" 3 :added]
          ["(start)" 4 nil] ["(stop)" 5 nil] ["(restart)" 6 :added]]
         (map (fn [[text number {:keys [change]}]] [text number change]) (shown :new-and-committed)))))

(deftest both-versions-side-by-side-share-their-rows
  (is (= [["(ns app.core)" "(ns app.core)"]
          ["(def unused 1)" ""]
          ["(def port 8080)" "(def port 8081)"]
          ["" "(def host \"localhost\")"]
          ["(start)" "(start)"]
          ["(stop)" "(stop)"]
          ["" "(restart)"]]
         (mapv (fn [pair] (mapv #(line-marks/row-text committed edited %) pair))
               (line-marks/paired-rows committed edited))))
  (is (= [[:removed :added] [:missing :added]]
         (mapv #(mapv :change %) (line-marks/paired-rows ["zzzz"] ["(start 1)" "(stop 2)"])))
      "new code in place of old begins on the same row"))

(deftest a-file-with-nothing-left-keeps-a-row-for-its-seam
  (is (= [{:gap-before :removed}] (line-marks/rows ["a" "b"] [] :current)))
  (is (= [{:gap-before :added}] (line-marks/rows [] ["a"] :committed)))
  (is (= "" (line-marks/row-text [] ["a"] {:gap-before :added}))))

(deftest changed-characters-count-screen-columns
  (let [[row] (line-marks/rows ["\tvalue"] ["\tvalues"] :current)
        letters-before 5]
    (is (= [(+ source/tab-size letters-before) (+ source/tab-size letters-before 1)] (:change-span row))
        "a tab reaches its stop")))

(deftest measures-size-the-page-for-what-it-shows
  (is (= 5 (:line-count (line-marks/measures committed edited :committed))))
  (is (= 8 (:line-count (line-marks/measures committed edited :committed-and-new))))
  (is (= 22 (:longest-line (line-marks/measures committed edited :current)))))

(deftest a-wrapped-line-keeps-its-marks-on-the-right-rows
  (let [line {:tokens [[:text "aaaaaaaa"] [:text "bbbbbbbb"] [:text "cccc"]] :number 1 :bracket-depth 0
              :change :changed :change-span [6 12] :gap-before :removed :gap-after :added}
        rows (highlight/row-lines {:wraps {0 {:breaks [8 16] :indent 2}}} [line])]
    (is (= [:changed :changed :changed] (map :change rows)) "every row of the line has its box")
    (is (= [[6 8] [2 6] nil] (map :change-span rows))
        "changed characters cut to each row, a later row drawn after the indent")
    (is (= [:removed nil nil] (map :gap-before rows)))
    (is (= [nil nil :added] (map :gap-after rows)))))

(deftest every-mark-has-a-color-on-each-sky
  (doseq [sky [:day :night]
          kind line-marks/kinds]
    (is (= 3 (count (palette/color-of sky (get line-marks/color-keys kind)))) (str kind " by " (name sky)))))
