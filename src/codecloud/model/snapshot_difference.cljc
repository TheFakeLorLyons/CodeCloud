(ns codecloud.model.snapshot-difference
  "What changed between two snapshots. Commits kept in memory share what
  agrees, and a view is sent only what differs from a snapshot it holds.")

(defn- parts-difference
  "The :parts of `after` that `before` lacks or has otherwise, and the keys :lost."
  [before after]
  {:parts (into {}
                (remove (fn [[part value]] (and (contains? before part) (= value (get before part)))))
                after)
   :lost (into [] (remove #(contains? after %)) (keys before))})

(defn- with-parts [before {:keys [parts lost]}]
  (merge (reduce dissoc before lost) parts))

(defn- identity-of [snapshot]
  (select-keys snapshot [:id :time]))

(defn difference
  "Page by page and part by part, since one commit can move the importance
  of every page. :base names `before`."
  [before after]
  (let [before-pages (:namespaces before)
        after-pages (:namespaces after)]
    (assoc (parts-difference (dissoc before :namespaces) (dissoc after :namespaces))
           :base (identity-of before)
           :changed (into {}
                          (keep (fn [[page-id page]]
                                  (let [earlier (get before-pages page-id)]
                                    (when (not= earlier page)
                                      [page-id (parts-difference earlier page)]))))
                          after-pages)
           :removed (into [] (remove #(contains? after-pages %)) (keys before-pages)))))

(defn patched [snapshot {:keys [changed removed] :as difference}]
  (assoc (with-parts snapshot difference)
         :namespaces (reduce-kv (fn [pages page-id page-difference]
                                  (update pages page-id with-parts page-difference))
                                (reduce dissoc (:namespaces snapshot) removed)
                                changed)))

;; Host and view each hold the last working tree and the last commit that
;; passed between them, exactly as sent.

(defn- kind-of [{:keys [id]}]
  (if (= :working-tree id) :working-tree :commit))

(defn holding [held snapshot]
  (assoc held (kind-of snapshot) snapshot))

(defn from-held
  "The difference to send, or nil when only the whole snapshot will do."
  [held snapshot]
  (some-> (or (get held (kind-of snapshot)) (:working-tree held))
          (difference snapshot)))

(defn rebuilt
  "The snapshot a difference stands for, or nil when its base isn't held."
  [held {:keys [base] :as difference}]
  (some #(when (= base (identity-of %)) (patched % difference)) (vals held)))

(defn- sharing-values
  "`share` goes into the values that differ."
  [before after share]
  (reduce-kv (fn [shared part value]
               (let [earlier (get before part)]
                 (assoc shared part (if (= earlier value) earlier (share earlier value)))))
             after
             after))

(defn sharing
  "`after`, unchanged, but in the memory of `before` where the two agree."
  [before after]
  (let [as-is (fn [_earlier value] value)
        pages (sharing-values (:namespaces before) (:namespaces after) #(sharing-values %1 %2 as-is))]
    (assoc (sharing-values before (dissoc after :namespaces) as-is)
           :namespaces pages)))
