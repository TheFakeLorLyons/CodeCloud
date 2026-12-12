(ns codecloud.presentation.shown
  "The pages the cloud shows of its snapshot, through its views and filter,
  with the texts and edit buffers it holds for them and the page or
  folder lifted out of the cloud."
  (:require [clojure.string :as string]
            [codecloud.model.restriction :as restriction]
            [codecloud.presentation.handling :refer [changed remember send-effect unchanged]]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.visibility :as visibility]))

(defn awaiting-snapshot?
  "True while the view waits for the snapshot it asked for."
  [state]
  (not= (:requested-snapshot-id state) (get-in state [:snapshot :id])))

(defn visible-ids
  "Ids of the pages the filter lets the view show."
  [state]
  (:visible-ids state))

(defn source-key
  "Key of a page's source text, its id and its files' content keys, which
  stay the same across commits that leave the files alone."
  [snapshot namespace-id]
  [namespace-id (mapv :content-key (get-in snapshot [:namespaces namespace-id :files]))])

(defn drawn-source-key
  "What drawing caches know a page's source by. It moves with a commit even
  while the text, and so `source-key`, stays."
  [source-key node]
  (if (some :base-key (:files node))
    [source-key (mapv :base-key (:files node))]
    source-key))

(defn source-of
  "Files of a namespace in the shown snapshot, when their text is here."
  [state namespace-id]
  (get (:sources state) (source-key (:snapshot state) namespace-id)))

(defn namespace-for-path
  "Id of the page holding the file at `path`, ignoring letter case when
  nothing matches exactly, as on Windows."
  [snapshot path]
  (let [holds? (fn [matches?] (some (fn [[id node]] (when (some #(matches? (:path %)) (:files node)) id))
                                    (:namespaces snapshot)))]
    (or (holds? #(= path %))
        (holds? #(= (string/lower-case path) (string/lower-case %))))))

(defn request-sources
  "[state effect] asking the host for the sources of `namespace-ids` not
  here and not asked for yet, with a nil effect when none are."
  [state namespace-ids]
  (let [snapshot (:snapshot state)
        batch-limit 16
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
      [state nil])))

(defn- folder-shown? [state shown-ids directory]
  (some #(= directory (page/directory (get-in state [:snapshot :namespaces %]))) shown-ids))

(defn settle-lifts
  "[state effects] setting down a lifted page or folder no longer shown."
  [state]
  (let [shown-ids (visible-ids state)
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
  "The state without the buffers the working tree has caught up with,
  those never changed and those whose last acknowledged edit the snapshot
  already holds."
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

(defn stop-editing
  "The state with no file being edited, and so no find open over one."
  [state]
  (settle-buffers (-> state (assoc :editing nil) (assoc-in [:find :open?] false))))

(defn- settle-editing
  "The state without its editing session when the page left the cloud or
  the cloud shows a commit."
  [state]
  (let [{:keys [namespace-id]} (:editing state)]
    (if (and namespace-id
             (or (not= :working-tree (get-in state [:snapshot :id]))
                 (not (contains? (visible-ids state) namespace-id))))
      (stop-editing state)
      state)))

(defn with-visibility
  "The state with the shown pages worked out again from the snapshot,
  views, filter, and header mode, then measured and colored. Editing
  stops once its page leaves the cloud."
  [{:keys [snapshot named-views view-filter header-mode] :as state}]
  (if snapshot
    (let [folded (if (= :hidden header-mode) (pairing/folding snapshot) {})
          shown-ids (reduce disj (visibility/visible-ids snapshot named-views view-filter) (keys folded))]
      (settle-editing (layer-coloring/recolored (assoc state
                                                       :visible-ids shown-ids
                                                       :visible-snapshot (restriction/restrict snapshot shown-ids folded))
                                                true)))
    state))

(defn save-filter
  "The state with a new view filter remembered, setting down what it hides
  and framing the cloud again when `refit?`."
  ([state view-filter] (save-filter state view-filter true))
  ([state view-filter refit?]
   (let [[settled lift-effects] (settle-lifts (with-visibility (assoc state :view-filter view-filter :menu nil)))]
     (apply changed settled
            (remember :view-filter view-filter)
            (cond-> lift-effects refit? (conj [:refit]))))))

(defn revealed
  "[state effect] with the pages `namespace-ids` shown, the filter changed
  as little as it can and remembered, or the state as it was when they
  show."
  [state namespace-ids]
  (if (every? (visible-ids state) namespace-ids)
    [state nil]
    (let [view-filter (visibility/reveal (:view-filter state) (:snapshot state) (:named-views state) namespace-ids)]
      [(with-visibility (assoc state :view-filter view-filter))
       (remember :view-filter view-filter)])))

(defn arrival-effects
  "Camera and source effects for a pending arrival from the editor, once
  its page is in the shown snapshot. A hidden page shows again."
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
  "Shows `snapshot`. Requests still unanswered are forgotten, so a page
  whose text never came asks again."
  [state snapshot]
  (let [[shown lift-effects] (settle-lifts
                              (cond-> (with-visibility (assoc state :snapshot snapshot :requested-sources #{}))
                                (not (contains? (:namespaces snapshot) (:hovered-id state))) (assoc :hovered-id nil)))
        {:keys [state effects]} (if (:arrival shown)
                                  (arrival-effects shown)
                                  (changed shown [:snapshot-shown (:id snapshot)]))]
    {:state state :effects (into lift-effects effects)}))

(defn select-snapshot [state snapshot-id]
  (let [state (assoc state :requested-snapshot-id snapshot-id)]
    (cond
      (= snapshot-id (get-in state [:snapshot :id])) (unchanged state)
      (and (= :working-tree snapshot-id) (:working-snapshot state)) (show-snapshot state (:working-snapshot state))
      :else (changed state (send-effect :view/select-snapshot {:snapshot-id snapshot-id})))))
