(ns codecloud.languages.runs-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.languages.runs :as runs]
            [codecloud.model.source :as source]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.page :as page]))

(defn- rows-read [rows-text]
  (loop [index 0
         rows []]
    (if (= index (count rows-text))
      rows
      (let [end (+ index 1 (* 3 (runs/number-at rows-text index)))]
        (recur end (conj rows (mapv vec (partition 3 (map #(runs/number-at rows-text %) (range (inc index) end))))))))))

(defn- rows-drawn
  "Worked out from the text, as the view does for an edited page."
  [facts text]
  (let [page-geometry (page/geometry [facts] 0.5)
        token-lines (highlight/tokenize-lines (:language facts) (source/split-lines (source/normalize-text text)))]
    (mapv #(runs/row-runs (:tokens %) (:code-characters page-geometry) runs/runs-per-row)
          (highlight/row-lines page-geometry (mapv #(hash-map :tokens %) token-lines)))))

(deftest a-rows-runs-keep-columns-and-merge-neighbors
  (let [tokens [[:bracket "("] [:special "defn"] [:space " "] [:definition "greet"] [:space " "]
                [:bracket "["] [:text "name"] [:bracket "]"]]]
    (is (= [[0 1 8] [1 4 5] [6 5 6] [12 1 8] [13 4 0] [17 1 8]] (runs/row-runs tokens 100 16)))
    (is (= [[0 1 8] [1 4 5] [6 12 6]] (runs/row-runs tokens 100 3)))
    (is (= [[0 1 8] [1 4 5] [6 4 6]] (runs/row-runs tokens 10 16)) "and stay inside the page"))
  (is (= [[4 1 0]] (runs/row-runs [[:space "\t"] [:text "x"]] 100 16)))
  (is (= [[0 2 1]] (runs/row-runs [[:comment ";"] [:comment ";"]] 100 16))))

(deftest the-host-gives-the-rows-the-view-would-draw
  (doseq [[path text] (concat (fixtures/file-texts fixtures/polyglot-root)
                              [["src/wide.clj" (str "(ns wide)\n\t(def a \"" (string/join " " (repeat 60 "word")) "\")\n\n;; " (apply str (repeat 230 "x")))]
                               ["wide.py" (str "    values = [" (string/join ", " (range 90)) "]\n")]])
          :let [facts (languages/analyze-file path text {})]
          :when (:minimap-rows facts)]
    (is (= (rows-drawn facts text) (rows-read (:minimap-rows facts))) path)))

(deftest only-files-colored-by-their-own-lexicon-have-rows
  (is (= "#" (:minimap-rows (languages/analyze-file "empty.py" "" {}))) "an empty file draws one empty row")
  (is (nil? (:minimap-rows (languages/analyze-file "Main.kt" "class Main {}" {})))
      "VS Code's extension for Kotlin colors it once it answers"))
