(ns codecloud.model.snapshot-difference
  "What changed between two snapshots, sent in place of the whole snapshot
  when few files changed, and the snapshot rebuilt from it.")

(defn difference
  "What turns snapshot `before` into `after`: :changed pages, :removed ids,
  :parts for the other keys of `after` that differ, and :base-time, the time
  of `before`."
  [before after]
  (let [before-namespaces (:namespaces before)
        after-namespaces (:namespaces after)]
    {:base-time (:time before)
     :changed (into {}
                    (remove (fn [[namespace-id facts]] (= facts (get before-namespaces namespace-id))))
                    after-namespaces)
     :removed (into [] (remove #(contains? after-namespaces %)) (keys before-namespaces))
     :parts (into {}
                  (remove (fn [[part value]] (= value (get before part))))
                  (dissoc after :namespaces))}))

(defn small-difference?
  "True when `difference` touches fewer than half the pages of `after`,
  so sending it saves most of sending `after` whole."
  [{:keys [changed removed]} after]
  (< (* 2 (+ (count changed) (count removed))) (count (:namespaces after))))

(defn applies-to?
  "True when `difference` was taken from `snapshot`."
  [patch snapshot]
  (and (some? snapshot) (= (:base-time patch) (:time snapshot))))

(defn patched
  "The snapshot `difference` makes of the snapshot it was taken from."
  [snapshot {:keys [changed removed parts]}]
  (-> (merge snapshot parts)
      (assoc :namespaces (merge (apply dissoc (:namespaces snapshot) removed) changed))))
