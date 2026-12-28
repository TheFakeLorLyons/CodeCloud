(ns codecloud.presentation.shown
  "The pages that show, with their texts and buffers, and what is lifted."
  (:require [clojure.string :as string]
            [codecloud.model.restriction :as restriction]
            [codecloud.presentation.handling :refer [changed remember send-effect unchanged]]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.visibility :as visibility]))

(defn awaiting-snapshot? [state]
  (not= (:requested-snapshot-id state) (get-in state [:snapshot :id])))

(defn history?
  "An earlier commit shows."
  [state]
  (not (contains? #{nil :working-tree} (get-in state [:snapshot :id]))))

(defn source-key
  "Stays the same across commits that leave the page's files alone."
  [snapshot namespace-id]
  [namespace-id (mapv :content-key (get-in snapshot [:namespaces namespace-id :files]))])

(defn drawn-source-key
  "Moves with each commit, for caches of drawings."
  [source-key node]
  (if (some :base-key (:files node))
    [source-key (mapv :base-key (:files node))]
    source-key))

(defn source-of
  "nil until the text is here. In the snapshot shown, unless given another."
  ([state namespace-id] (source-of state namespace-id (:snapshot state)))
  ([state namespace-id snapshot] (get (:sources state) (source-key snapshot namespace-id))))

(defn namespace-for-path
  "Ignores case when nothing matches exactly, as on Windows."
  [snapshot path]
  (let [holds? (fn [matches?] (some (fn [[id node]] (when (some #(matches? (:path %)) (:files node)) id))
                                    (:namespaces snapshot)))]
    (or (holds? #(= path %))
        (holds? #(= (string/lower-case path) (string/lower-case %))))))

(defn request-sources
  "[state effect], a nil effect when nothing is missing. In the snapshot
  shown, unless given another."
  ([state namespace-ids] (request-sources state namespace-ids (:snapshot state)))
  ([state namespace-ids snapshot]
   (let [batch-limit 16
         wanted (into []
                      (comp (filter #(contains? (:namespaces snapshot) %))
                            (map (fn [namespace-id] {:namespace-id namespace-id
                                                     :source-key (source-key snapshot namespace-id)}))
                            (remove #(contains? (:sources state) (:source-key %)))
                            (remove #(contains? (:requested-sources state) (:source-key %)))
                            (take batch-limit))
                      (distinct namespace-ids))]
     (if (and snapshot (seq wanted))
       [(update state :requested-sources into (map :source-key wanted))
        (send-effect :view/request-sources {:snapshot-id (:id snapshot) :namespaces wanted})]
       [state nil]))))

(defn- folder-shown? [state shown-ids directory]
  (some #(= directory (page/directory (get-in state [:snapshot :namespaces %]))) shown-ids))

(defn settle-lifts
  "[state effects]. Sets down what no longer shows."
  [state]
  (let [shown-ids (:visible-ids state)
        {:keys [focused-id lifted-folder]} state
        page-gone? (and focused-id (not (contains? shown-ids focused-id)))
        folder-gone? (and lifted-folder (not (folder-shown? state shown-ids lifted-folder)))]
    [(cond-> state
       page-gone? (assoc :focused-id nil)
       folder-gone? (assoc :lifted-folder nil))
     (cond-> []
       page-gone? (conj [:set-down focused-id])
       folder-gone? (conj [:set-down-folder lifted-folder]))]))

(defn set-down-everything [state]
  (let [{:keys [focused-id lifted-folder]} state]
    [(assoc state :focused-id nil :lifted-folder nil)
     (cond-> []
       focused-id (conj [:set-down focused-id])
       lifted-folder (conj [:set-down-folder lifted-folder]))]))

(defn- working-content-keys [state]
  (into {}
        (for [node (vals (get-in state [:working-snapshot :namespaces]))
              {:keys [path content-key]} (:files node)]
          [path content-key])))

(defn settle-buffers
  "Drops buffers the working tree has caught up with."
  [state]
  (let [editing-path (get-in state [:editing :path])
        content-keys (delay (working-content-keys state))]
    (update state :buffers
            (fn [buffers]
              (into {}
                    (remove (fn [[path {:keys [revision acked acked-key]}]]
                              (and (not= path editing-path)
                                   (or (zero? revision)
                                       (and (= revision acked)
                                            (some? acked-key)
                                            (= acked-key (get @content-keys path)))))))
                    buffers)))))

(defn stop-editing [state]
  (settle-buffers (-> state (assoc :editing nil) (assoc-in [:find :open?] false))))

(defn- settle-editing [state]
  (let [{:keys [namespace-id]} (:editing state)]
    (if (and namespace-id
             (or (not= :working-tree (get-in state [:snapshot :id]))
                 (not (contains? (:visible-ids state) namespace-id))))
      (stop-editing state)
      state)))

(defn visible-part
  "{:visible-ids :visible-snapshot} of any snapshot, under the filter in
  force."
  [{:keys [named-views view-filter header-mode]} snapshot]
  (let [folded (if (= :hidden header-mode) (pairing/folding snapshot) {})
        shown-ids (reduce disj (visibility/visible-ids snapshot named-views view-filter) (keys folded))]
    {:visible-ids shown-ids
     :visible-snapshot (restriction/restrict snapshot shown-ids folded)}))

(defn with-visibility
  "Works out the shown pages again, measured and colored."
  [{:keys [snapshot] :as state}]
  (if snapshot
    (settle-editing (layer-coloring/recolored (merge state (visible-part state snapshot)) true))
    state))

(defn save-filter [state view-filter refit?]
  (let [[settled lift-effects] (settle-lifts (with-visibility (assoc state :view-filter view-filter :menu nil)))]
    (apply changed settled
           (remember :view-filter view-filter)
           (cond-> lift-effects refit? (conj [:refit])))))

(defn revealed
  "[state effect], changing the filter as little as it can."
  [state namespace-ids]
  (if (every? (:visible-ids state) namespace-ids)
    [state nil]
    (let [view-filter (visibility/reveal (:view-filter state) (:snapshot state) (:named-views state) namespace-ids)]
      [(with-visibility (assoc state :view-filter view-filter))
       (remember :view-filter view-filter)])))

(defn arrival-effects
  "For arriving from the editor, once the page is here."
  [state]
  (let [{:keys [path] :as arrival} (:arrival state)
        namespace-id (when (and arrival (:snapshot state))
                       (namespace-for-path (:snapshot state) path))]
    (if namespace-id
      (let [[shown-state filter-effect] (revealed state [namespace-id])
            [state source-effect] (request-sources (assoc shown-state :arrival nil) [namespace-id])]
        (changed state filter-effect source-effect [:arrive (assoc arrival :namespace-id namespace-id)]))
      (changed (assoc state :arrival nil) [:snapshot-shown (get-in state [:snapshot :id])]))))

(defn show-snapshot
  "Forgets unanswered requests, so a page whose text never came asks again."
  [state snapshot]
  (let [[shown lift-effects] (settle-lifts
                              (cond-> (with-visibility (assoc state :snapshot snapshot :requested-sources #{}))
                                (not (contains? (:namespaces snapshot) (:hovered-id state))) (assoc :hovered-id nil)))
        {:keys [state effects]} (if (:arrival shown)
                                  (arrival-effects shown)
                                  (changed shown [:snapshot-shown (:id snapshot)]))]
    {:state state :effects (into lift-effects effects)}))

(defn select-snapshot
  "`next-id` is the commit likely wanted after it, for the host to read
  ahead."
  ([state snapshot-id] (select-snapshot state snapshot-id nil))
  ([state snapshot-id next-id]
   (let [asked? (= snapshot-id (:requested-snapshot-id state))
         state (assoc state :requested-snapshot-id snapshot-id :awaited-place nil)]
     (cond
       (or asked? (= snapshot-id (get-in state [:snapshot :id]))) (unchanged state)
       (and (= :working-tree snapshot-id) (:working-snapshot state)) (show-snapshot state (:working-snapshot state))
       :else (changed state (send-effect :view/select-snapshot (cond-> {:snapshot-id snapshot-id}
                                                                 next-id (assoc :next-id next-id))))))))
