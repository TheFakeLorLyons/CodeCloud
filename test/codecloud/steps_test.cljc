(ns codecloud.steps-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.steps :as steps]))

(defn- noting
  "Adds, and notes in `worked` what it was asked."
  [worked & numbers]
  (swap! worked conj (vec numbers))
  (reduce + numbers))

(defn- newly-worked [worked work]
  (reset! worked [])
  (let [step (work)]
    [step (set @worked)]))

(deftest a-step-works-only-on-what-reads-otherwise
  (let [worked (atom [])
        first-step (steps/each nil [noting worked 10] {:a [1] :b [2 3]})
        [second-step newly] (newly-worked worked #(steps/each first-step [noting worked 10] {:a [1] :b [2 4] :c [5]}))]
    (is (= {:a 11 :b 15} (steps/results first-step)))
    (is (= {:a 11 :b 16 :c 15} (steps/results second-step)))
    (is (= #{[10 2 4] [10 5]} newly))
    (testing "what every item reads is among the first arguments"
      (is (= #{[20 1] [20 2 4]} (second (newly-worked worked #(steps/each second-step [noting worked 20] {:a [1] :b [2 4]}))))))
    (testing "an item that went is not remembered"
      (is (= {:a 11} (steps/results (steps/each second-step [noting worked 10] {:a [1]})))))))

(deftest a-step-can-be-one-call
  (let [worked (atom [])
        first-step (steps/whole nil [noting worked 1 2])]
    (is (= 3 (:result first-step)))
    (is (= [first-step #{}] (newly-worked worked #(steps/whole first-step [noting worked 1 2]))))
    (is (= 4 (:result (steps/whole first-step [noting worked 1 3]))))))
