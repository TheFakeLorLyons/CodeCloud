(ns codecloud.model.source-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.source :as source]))

(deftest tabs-expand-to-their-stops
  (is (= "a   b" (source/expand-tabs "a\tb" 0)))
  (is (= "  b" (source/expand-tabs "\tb" 2)))
  (is (= "plain" (source/expand-tabs "plain" 0))))

(deftest a-long-line-wraps-between-words
  (testing "a line that fits stays one row"
    (is (nil? (source/wrapping "short" 10)))
    (is (nil? (source/wrapping "exactly 10" 10))))
  (testing "a row ends after the last space that lets it fit"
    (is (= {:breaks [8 14] :indent 0} (source/wrapping "one two three four five" 10))))
  (testing "a word longer than a row breaks at the row's end"
    (is (= {:breaks [10] :indent 0} (source/wrapping "abcdefghijklmnop" 10))))
  (testing "later rows begin with the line's own indent"
    (is (= {:breaks [10 15 21] :indent 4} (source/wrapping "    alpha beta gamma delta" 14)))))

(deftest lines-are-measured-as-pages-show-them
  (let [prose (apply str (repeat 30 "word "))]
    (is (= {:line-count 3 :longest-line 150 :wrapped-lines {2 {:breaks [100] :indent 0}}}
           (source/line-measures ["short" prose "\tx"])))
    (is (= {:line-count 2 :longest-line 5} (source/line-measures ["a" "\tx"]))
        "a tab reaches its stop, and a file whose lines fit names no wrapping")))

(deftest offsets-have-lines-and-columns
  (let [text "(ns app.save)\n\n(defn save!\n  [file])"]
    (is (= [[0 0] [0 13] [1 0] [2 0] [3 8]] (map #(source/position-at text %) [0 13 14 15 (dec (count text))])))
    (is (= [0 13 14 15 (count text)] (map #(source/offset-of text (source/position-at text %)) [0 13 14 15 (count text)])))))

(deftest text-is-spliced-in-many-places
  (is (= "one 2 three 4!" (source/spliced "one two three four" [[14 18 "4"] [4 7 "2"] [18 18 "!"]])))
  (is (= "abc" (source/spliced "c" [[0 0 "a"] [0 0 "b"]])) "those at one place in their order"))

(deftest a-docstring-loses-the-indentation-under-its-first-line
  (is (= ["What it does." "" "How:" "  - so"] (source/docstring-lines ["What it does." "" "  How:" "    - so"])))
  (is (= ["Alone"] (source/docstring-lines ["Alone"])))
  (is (= [""] (source/docstring-lines []))))

(deftest a-path-is-in-the-folders-above-it
  (is (= [true true true false false] (map #(source/inside? "src/app/a.clj" %) ["" "src/app" "src/app/a.clj" "src/ap" "test"])))
  (is (source/inside? "" "")))

(deftest long-text-is-cut-short
  (is (= ["word" "wor…"] (map #(source/clipped "word" %) [4 3]))))
