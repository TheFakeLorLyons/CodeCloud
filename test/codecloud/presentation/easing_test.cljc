(ns codecloud.presentation.easing-test
  (:require [clojure.test :refer [deftest is]]
            [codecloud.presentation.easing :as easing]))

(deftest easing-lands
  (let [rate 4
        frames (fn [from to seconds] (take-while #(not= to %) (iterate #(easing/approach % to rate seconds) from)))]
    (is (= [39 39] [(count (frames 1.0 0.0 0.06)) (count (frames 0.0 1.0 0.06))]) "on nothing as soon as on one")
    (is (= 0.0 (easing/approach 0.0 0.0 rate 0.06)))
    (is (< (abs (- (easing/approach 0.0 1.0 rate 0.2) (easing/approach (easing/approach 0.0 1.0 rate 0.1) 1.0 rate 0.1))) 1e-9)
        "at the same pace at any frame rate")))
