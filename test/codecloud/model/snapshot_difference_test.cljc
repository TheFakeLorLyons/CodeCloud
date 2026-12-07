(ns codecloud.model.snapshot-difference-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.snapshot-difference :as snapshot-difference]))

(defn- page [namespace-id lines]
  {:name namespace-id :files [{:path (str "src/" namespace-id ".clj")}] :metrics {:lines lines}})

(def ^:private before
  {:id :working-tree
   :label "Working tree"
   :time 100
   :namespaces (into {} (map (fn [namespace-id] [namespace-id (page namespace-id 10)])) ["a" "b" "c" "d" "e" "f" "g" "h"])
   :edges [{:from "a" :to "b"}]
   :cycles []})

(deftest differences-between-snapshots
  (let [after (-> before
                  (assoc :time 200)
                  (assoc-in [:namespaces "b"] (page "b" 12))
                  (update :namespaces dissoc "c")
                  (assoc-in [:namespaces "k"] (page "k" 5)))
        difference (snapshot-difference/difference before after)]
    (testing "only the pages and parts that changed travel"
      (is (= 100 (:base-time difference)))
      (is (= {"b" (page "b" 12) "k" (page "k" 5)} (:changed difference)))
      (is (= ["c"] (:removed difference)))
      (is (= {:time 200} (:parts difference))))
    (testing "the difference rebuilds the new snapshot from the one it was taken from, and from no other"
      (is (snapshot-difference/applies-to? difference before))
      (is (not (snapshot-difference/applies-to? difference after)))
      (is (not (snapshot-difference/applies-to? difference nil)))
      (is (= after (snapshot-difference/patched before difference))))
    (testing "new edges travel as a part"
      (let [linked (assoc after :edges [{:from "a" :to "b"} {:from "b" :to "k"}])]
        (is (= #{:time :edges} (set (keys (:parts (snapshot-difference/difference before linked))))))))
    (testing "a difference touching half the pages or more goes whole instead"
      (is (snapshot-difference/small-difference? difference after))
      (let [rescored (update after :namespaces
                             (fn [namespaces] (into {} (map (fn [[namespace-id facts]] [namespace-id (assoc facts :importance 1)])) namespaces)))]
        (is (not (snapshot-difference/small-difference? (snapshot-difference/difference before rescored) rescored)))))))
