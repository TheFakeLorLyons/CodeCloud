(ns codecloud.packed-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.packed :as packed]))

(defn- returned [value]
  (packed/read (packed/write value)))

(deftest every-kind-of-value-comes-back
  (doseq [value [nil true false 0 -1.5 "" "a \"quoted\" line\n\u2028 ☁" :a :a/b 'sym 'a/b
                 [] {} #{} [nil [1 [2]]] {:a {:b {:c nil}}} #{:a "a" 1} {"a.b" 1 nil 2 [1] 3}
                 {:a 1 "a" 2} ##Inf ##-Inf #inst "2026-12-22T00:00:00.000-00:00"
                 (vec (range 100)) (set (range 100)) (zipmap (range 100) (range)) (zipmap (map #(keyword (str "k" %)) (range 40)) (range))
                 [{:a 1 :b 2} {:b 3 :a 4} {:a 5 :b 6}]]]
    (is (= value (returned value)) (pr-str value)))
  (is (js/isNaN (returned ##NaN)))
  (testing "in the kind of collection it was"
    (is (vector? (returned [1])))
    (is (list? (returned (map inc [1 2]))))
    (is (= [2 3] (returned (map inc [1 2]))))
    (is (= {:b 1 :a 2} (returned (sorted-map :b 1 :a 2)))))
  (testing "keeping the order of a small map"
    (is (= [:z :a :m] (keys (returned (array-map :z 1 :a 2 :m 3)))))))

(deftest maps-that-came-back-work-as-any-map
  (let [small (returned {:a 1 :b 2})
        large (returned (zipmap (map #(keyword (str "k" %)) (range 9)) (range)))]
    (is (= {:a 1 :b 2 :c 3} (assoc small :c 3)))
    (is (= {:b 2} (dissoc small :a)))
    (is (= 3 (:k3 large)))
    (is (= (hash {:a 1 :b 2}) (hash small)))
    (is (= {small 1} {{:b 2 :a 1} 1}))))

(deftest facts-come-back-as-they-were
  (doseq [[path text] (fixtures/file-texts fixtures/polyglot-root)
          :let [file-facts (languages/analyze-file path text {})]]
    (is (= file-facts (returned file-facts)) path)))
