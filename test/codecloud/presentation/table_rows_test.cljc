(ns codecloud.presentation.table-rows-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.table-rows :as table-rows]))

(deftest rows-are-taken-and-given-back
  (let [[first-start free] (table-rows/taken (sorted-map 0 10) 3)
        [second-start free] (table-rows/taken free 4)
        [third-start full] (table-rows/taken free 3)]
    (is (= [0 3 7] [first-start second-start third-start]))
    (is (nil? (table-rows/taken full 1)))
    (testing "a gap serves whoever fits it"
      (let [gap (table-rows/given-back full 3 4)]
        (is (nil? (table-rows/taken gap 5)))
        (is (= [3 {5 2}] (table-rows/taken gap 2)))))
    (testing "and joins the free rows on both sides"
      (is (= {0 10} (-> full
                        (table-rows/given-back 0 3)
                        (table-rows/given-back 7 3)
                        (table-rows/given-back 3 4)))))))

(deftest any-order-of-taking-and-giving-leaves-every-row-free
  (let [row-count 200
        lengths [7 1 12 30 3 3 50 2 9 14]
        [held free] (reduce (fn [[held free] length]
                              (let [[start remaining] (table-rows/taken free length)]
                                [(conj held [start length]) remaining]))
                            [[] (sorted-map 0 row-count)]
                            lengths)]
    (is (apply distinct? (mapcat (fn [[start length]] (range start (+ start length))) held)))
    (doseq [order [held (rseq held) (concat (take-nth 2 held) (take-nth 2 (rest held)))]]
      (is (= {0 row-count} (reduce (fn [free [start length]] (table-rows/given-back free start length)) free order))))))
