(ns codecloud.model.excerpt-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.excerpt :as excerpt]))

(def ^:private lines
  ["(ns app.save)" "" "(defn write! [file]" "  (spit file 1)" "  true)" "" ";; Saving" "" "(defn save! [file]"
   "  (do (write! file) true))" "" "" "(def limit 3)"])

(def ^:private definitions
  [{:name "write!" :line 3 :end-line 5} {:name "save!" :line 9 :end-line 10} {:name "limit" :line 13 :end-line 13}])

(defn- spans [& parts]
  (:spans (excerpt/find-parts lines definitions parts)))

(deftest a-part-is-found-by-name-words-or-lines
  (is (= [[9 10]] (spans 'save!)))
  (is (= [[3 3] [9 10]] (spans "[file]" "do (write!")))
  (testing "words over several lines"
    (is (= [[4 5]] (spans "(spit file 1)\n  true"))))
  (testing "from one place to another"
    (is (= [[4 5]] (spans [4 5])))
    (is (= [[7 10]] (spans [";; Saving" "true))"])))
    (is (= [[12 13]] (spans [12 900])))))

(deftest parts-show-in-order-and-together-when-close
  (is (= [[3 5] [9 10]] (spans 'save! 'write!)))
  (is (= [[3 10]] (spans 'write! [7 8] 'save!)) "a gap of one line is shown"))

(deftest parts-the-file-lacks-are-told
  (is (= {:spans [[13 13]] :missing ['gone! "nowhere" [40 50] "" [9 3]]}
         (excerpt/find-parts lines definitions ['gone! 'limit "nowhere" [40 50] "" [9 3]]))))

(defn- with-lines
  "In place of the lines from `start` to `end`, zero-based and half open."
  [start end & added]
  (into (into (subvec lines 0 start) added) (subvec lines end)))

(deftest parts-move-with-the-text
  (let [moved #(excerpt/moved [[3 5] [9 10]] lines %)]
    (is (= [[3 5] [9 10]] (moved (assoc lines 3 "  (spit file 2)"))))
    (is (= [[4 6] [10 11]] (moved (with-lines 0 0 ";; Saves"))))
    (is (= [[3 6] [10 11]] (moved (with-lines 4 4 "  ;; It is written"))) "and grow with it")
    (is (= [[3 6] [10 11]] (moved (with-lines 5 5 ";; Written"))) "also at their ends")
    (is (= [[3 4] [8 9]] (moved (with-lines 3 4))))
    (is (= [[6 7]] (moved (with-lines 2 5))) "a part whose lines all went is gone")
    (is (= [[3 7]] (moved (with-lines 4 8 "  true)"))) "and two that meet are one")))

(deftest the-first-lines-of-some-parts
  (is (= [[3 5] [9 10]] (excerpt/first-lines [[3 5] [9 10]] 5)))
  (is (= [[3 5] [9 9]] (excerpt/first-lines [[3 5] [9 10]] 4)))
  (is (= [[3 4]] (excerpt/first-lines [[3 5] [9 10]] 2)))
  (is (= [] (excerpt/first-lines [] 2))))

(deftest measures-keep-the-files-line-numbers
  (let [{:keys [line-count longest-line wrapped-lines]} (excerpt/measures lines [[3 5] [9 10]] 20)]
    (is (= 13 line-count))
    (is (= 20 longest-line))
    (is (= [10] (keys wrapped-lines)))))
