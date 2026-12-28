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

(deftest snapshots-share-what-they-agree-on
  (let [copied (fn [value] (into {} (map (fn [[k v]] [k (if (map? v) (into {} v) v)])) value))
        after (-> (update before :namespaces copied)
                  (assoc :id "c1" :edges [{:from "a" :to "b"}])
                  (assoc-in [:namespaces "b"] (page "b" 12))
                  (update :namespaces dissoc "c"))
        shared (snapshot-difference/sharing before after)
        same-object? (fn [path] (identical? (get-in before path) (get-in shared path)))]
    (is (= after shared))
    (is (= after (snapshot-difference/sharing nil after)))
    (is (same-object? [:namespaces "a"]))
    (is (same-object? [:edges]))
    (testing "a page that changed shares the values that did not"
      (is (not (same-object? [:namespaces "b"])))
      (is (same-object? [:namespaces "b" :files])))))

(deftest differences-between-snapshots
  (let [after (-> before
                  (assoc :time 200)
                  (assoc-in [:namespaces "b"] (page "b" 12))
                  (update :namespaces dissoc "c")
                  (assoc-in [:namespaces "k"] (page "k" 5)))
        difference (snapshot-difference/difference before after)]
    (testing "only the parts that changed travel, of the snapshot and of each page"
      (is (= {:base {:id :working-tree :time 100}
              :parts {:time 200}
              :lost []
              :changed {"b" {:parts {:metrics {:lines 12}} :lost []}
                        "k" {:parts (page "k" 5) :lost []}}
              :removed ["c"]}
             difference))
      (is (= after (snapshot-difference/patched before difference))))
    (testing "a commit that moves the importance of every page sends little more than that"
      (let [rescored (update before :namespaces update-vals #(assoc % :importance 1))]
        (is (= #{{:parts {:importance 1} :lost []}}
               (set (vals (:changed (snapshot-difference/difference before rescored))))))))
    (testing "what is gone after is gone from the snapshot rebuilt"
      (let [marked (-> before
                       (assoc :note "for a while")
                       (assoc-in [:namespaces "a" :cycle-severity] :error))]
        (is (= before (snapshot-difference/patched marked (snapshot-difference/difference marked before))))))))

(defn- commit [sha time lines]
  (-> before
      (assoc :id sha :label sha :time time)
      (assoc-in [:namespaces "a"] (page "a" lines))))

(deftest host-and-view-keep-in-step
  (let [sent [before
              (commit "c1" 90 9)
              (commit "c2" 80 8)
              (assoc-in before [:namespaces "d"] (page "d" 30))
              (update (commit "c3" 80 7) :namespaces dissoc "e")]
        send-next (fn [{:keys [host view]} snapshot]
                    (let [difference (snapshot-difference/from-held host snapshot)
                          shown (if difference (snapshot-difference/rebuilt view difference) snapshot)]
                      (is (= snapshot shown))
                      {:host (snapshot-difference/holding host snapshot)
                       :view (snapshot-difference/holding view shown)
                       :differences (some? difference)}))
        steps (rest (reductions send-next {:host {} :view {}} sent))]
    (is (= [false true true true true] (map :differences steps)))
    (testing "a commit is taken from the last one, not from the working tree"
      (is (= {:id "c1" :time 90} (:base (snapshot-difference/from-held (:host (second steps)) (commit "c2" 80 8))))))
    (testing "a view that holds no such snapshot can't rebuild one"
      (is (nil? (snapshot-difference/rebuilt {:working-tree before}
                                             (snapshot-difference/difference (commit "c1" 90 9) (commit "c2" 80 8))))))))
