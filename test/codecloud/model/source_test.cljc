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
