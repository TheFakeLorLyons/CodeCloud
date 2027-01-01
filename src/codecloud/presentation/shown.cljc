(ns codecloud.presentation.shown
  "The pages that show, with their texts and buffers, and what is lifted."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.restriction :as restriction]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.file-texts :as file-texts]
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

(defn drawn-node
  "The page as it is drawn. The boxes behind changed lines come of the last
  commit's text, so its files have that only while the Changes layer is on."
  [{:keys [active-layers]} node]
  (cond-> node
    (not (contains? active-layers :changes)) (update :files (partial mapv #(dissoc % :base-key :base-text)))))

(defn drawn-source-key
  "Moves with each commit, for caches of drawings."
  [source-key node]
  (if (some :base-key (:files node))
    [source-key (mapv :base-key (:files node))]
    source-key))

(defn name-snapshot
  "The snapshot that names are looked up in."
  [{:keys [tour working-snapshot visible-snapshot]}]
  (if tour working-snapshot visible-snapshot))

(defn new-buffer
  "For a file that the cloud leaves out too, which has no page."
  [state path text]
  (let [{:keys [namespace-id language]} (file-texts/file-now state path)
        language (or language (:id (catalog/language-by-name path)) :plain)
        opened (editing-state/buffer text)]
    (assoc opened
           :namespace-id namespace-id
           :path path
           :language language
           :unit (editing-state/indent-unit (:lines opened) language)
           :revision 0
           :acked 0
           :acked-key nil
           :epoch (get-in state [:document-epochs path] 0))))

(defn open-buffer
  "The file's buffer, a new one when it has none. nil before its text is
  here."
  [state path]
  (or (get-in state [:buffers path])
      (when-let [lines (:lines (file-texts/file-now state path))]
        (new-buffer state path (string/join "\n" lines)))))

(defn- edited-place
  "What a change proposes has no buffer among those of the files until it
  is made."
  [{{:keys [path proposed?]} :editing}]
  (if proposed? [:tour :proposed] [:buffers path]))

(defn edited-buffer
  "What the caret is in, or nil."
  [state]
  (when (:editing state)
    (get-in state (edited-place state))))

(defn with-edited-buffer [state buffer]
  (assoc-in state (edited-place state) buffer))

(defn selected-lines
  "{:path :lines}, the lines [from to] selected on a page, counted from
  one. nil without any."
  [{:keys [editing buffers]} page-id]
  (let [buffer (get buffers (:path editing))]
    (when (and (= page-id (:namespace-id editing)) (editing-state/selected? buffer))
      (let [indexes (editing-state/selected-lines buffer)]
        {:path (:path editing) :lines [(inc (first indexes)) (inc (last indexes))]}))))

(defn request-sources
  "[state effect], a nil effect when nothing is missing. In the snapshot
  shown, unless given another."
  ([state namespace-ids] (request-sources state namespace-ids (file-texts/text-snapshot state)))
  ([state namespace-ids snapshot]
   (let [batch-limit 16
         wanted (into []
                      (comp (filter #(contains? (:namespaces snapshot) %))
                            (map (fn [namespace-id] {:namespace-id namespace-id
                                                     :source-key (file-texts/source-key snapshot namespace-id)}))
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

(defn stop-editing [{:keys [tour] :as state}]
  (settle-buffers (cond-> (-> state (assoc :editing nil) (assoc-in [:find :open?] false))
                    (:proposed tour) (update :tour dissoc :proposed))))

(defn- settle-editing
  "A slide shows its code whatever the cloud shows."
  [state]
  (let [{:keys [namespace-id piece]} (:editing state)]
    (if (and namespace-id
             (not piece)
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
    (settle-editing (layer-coloring/recolored (merge state (visible-part state snapshot))))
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
                       (file-texts/namespace-for-path (:snapshot state) path))]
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
