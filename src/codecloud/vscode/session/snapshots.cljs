(ns codecloud.vscode.session.snapshots
  "Reading the codebase for a session: the working tree as it changes,
  commits, sources, and what is left out."
  (:require [codecloud.io.analyzer :as analyzer]
            [codecloud.io.commit-reads :as commit-reads]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.config :as config]
            [codecloud.model.snapshot-difference :as snapshot-difference]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agent-edits :as agent-edits]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.settings :as settings]))

(defn views-message [configuration]
  (protocol/message :host/views {:views (:views configuration)
                                 :color-layers (config/color-layer-specs configuration)
                                 :models (:models configuration)
                                 :commands (:commands configuration)}))

(declare analyze!)

(defn post-snapshot!
  "As its difference from one the view holds, when it holds any."
  [{:keys [state] :as session} snapshot]
  (let [difference (snapshot-difference/from-held (:held-snapshots @state) snapshot)]
    (swap! state update :held-snapshots snapshot-difference/holding snapshot)
    (common/post! session (if difference
                            (protocol/message :host/snapshot-patch difference)
                            (protocol/message :host/snapshot {:snapshot snapshot})))))

(defn- finish-analysis! [{:keys [state] :as session}]
  (swap! state #(assoc % :analyzing? false :analysis-milliseconds (- (js/Date.now) (:analysis-started %))))
  (common/post-status! session nil nil)
  (when (:analyze-again? @state)
    (swap! state assoc :analyze-again? false)
    (analyze! session)))

(defn analyze!
  "A request while an analysis runs queues one more. A result read with an
  older configuration is dropped."
  [{:keys [analyzer state] :as session}]
  (cond
    (:disposed? @state) nil
    (:analyzing? @state) (swap! state assoc :analyze-again? true)
    :else
    (let [configuration (:configuration @state)]
      (swap! state assoc :analyzing? true :analysis-started (js/Date.now))
      (common/post-status! session "Reading the codebase" nil)
      (-> (analyzer/analyze-working-tree analyzer configuration
                                         {:on-progress (fn [{:keys [done total]}]
                                                         (common/post-status! session (str "Reading " done " of " total " files")
                                                                              (/ done (max 1 total))))
                                          :open-text (common/unsaved-text-finder (:root-directory session))})
          (task/then (fn [{:keys [snapshot notices]}]
                       (when (identical? configuration (:configuration @state))
                         (when-not (identical? snapshot (:working-snapshot @state))
                           (swap! state assoc :working-snapshot snapshot)
                           (post-snapshot! session snapshot))
                         (doseq [notice notices] (common/post-notice! session notice)))))
          (task/recover (fn [error]
                          (common/log! session (str "Analysis failed: " (task/error-text error)))
                          (common/post-notice! session (str "CodeCloud could not read this folder: " (task/error-text error)))))
          (task/then (fn [_] (finish-analysis! session)))))))

(defn load-history!
  "Only the latest of overlapping reads counts."
  [{:keys [analyzer state] :as session}]
  (let [load-number (:history-loads (swap! state update :history-loads (fnil inc 0)))]
    (-> (analyzer/repository-root analyzer)
        (task/then (fn [repository-root]
                     (if repository-root
                       (task/then (analyzer/history analyzer (:configuration @state) (settings/history-limit))
                                  (fn [commits] {:commits commits :available? true}))
                       {:commits [] :available? false})))
        (task/then (fn [history]
                     (when (= load-number (:history-loads @state))
                       (swap! state assoc :history history)
                       (common/post! session (protocol/message :host/history history)))))
        (task/recover (fn [error] (common/log! session (str "Reading history failed: " (task/error-text error))))))))

(defn- analyze-soon!
  "Waits for a pause as long as the last analysis took. When changes never
  pause, still runs every four pauses."
  [{:keys [state] :as session}]
  (let [least-pause 400
        longest-pause 3000
        pauses-waited 4
        pause (-> (or (:analysis-milliseconds @state) 0) (max least-pause) (min longest-pause))
        now (js/Date.now)
        first-change (or (:first-unanalyzed-change @state) now)
        latest-start (+ first-change (* pauses-waited pause))]
    (swap! state assoc :first-unanalyzed-change first-change)
    (common/debounce! session :analyze (max 0 (min pause (- latest-start now)))
                      (fn []
                        (swap! state dissoc :first-unanalyzed-change)
                        (analyze! session)))))

(defn- watch-sources! [{:keys [host root-directory state] :as session}]
  (api/dispose! (:source-watchers @state))
  (let [configuration (:configuration @state)
        wanted? (analyzer/wanted-path-predicate configuration)
        on-source (fn [changed-path]
                    (when (wanted? (files/relative-path root-directory changed-path))
                      (agent-edits/disk-changed! host changed-path)
                      (analyze-soon! session)))
        on-rules (fn [_] (analyze-soon! session))]
    (swap! state assoc :source-watchers
           [(folders/watch! root-directory "**/*" on-source)
            (folders/watch! root-directory "**/.gitignore" on-rules)])))

(defn load-configuration!
  "Reads the cloud file and deps.edn. Only the latest of overlapping reads counts."
  [{:keys [analyzer document state] :as session}]
  (let [load-number (:configuration-loads (swap! state update :configuration-loads (fnil inc 0)))]
    (task/then (analyzer/read-configuration analyzer (documents/document-text document))
               (fn [{:keys [config problems]}]
                 (when (and (= load-number (:configuration-loads @state)) (not (:disposed? @state)))
                   (let [previous (:configuration @state)
                         config (assoc config :shown-ignored (:shown-ignored @state))]
                     (when (not= problems (:problems @state))
                       (doseq [problem problems] (common/post-notice! session problem)))
                     (swap! state assoc :problems problems)
                     (common/post! session (views-message config))
                     (when (not= config previous)
                       (swap! state assoc :configuration config)
                       (analyzer/forget-snapshots! analyzer)
                       (watch-sources! session)
                       (analyze! session)
                       (load-history! session))))))))

(defn show-ignored!
  "`shown-paths` are the ignored folders and files to show."
  [{:keys [analyzer state] :as session} shown-paths]
  (swap! state assoc :shown-ignored shown-paths)
  (when (:configuration @state)
    (swap! state update :configuration assoc :shown-ignored shown-paths)
    (analyzer/forget-snapshots! analyzer)
    (watch-sources! session)
    (analyze! session)
    (load-history! session)))

(defmethod common/handle-message :view/list-ignored [{:keys [analyzer state] :as session} {folder :path}]
  (when-let [configuration (:configuration @state)]
    (-> (analyzer/ignored-entries analyzer configuration (or folder ""))
        (task/then (fn [{:keys [entries more]}]
                     (common/post! session (protocol/message :host/ignored {:path folder :entries entries :more more}))))
        (task/recover (fn [error]
                        (common/log! session (str "Listing what the cloud leaves out failed: " (task/error-text error))))))))

(defn- snapshot-at-hand
  "nil when it is still to be read."
  [{:keys [analyzer state]} snapshot-id]
  (if (= :working-tree snapshot-id)
    (:working-snapshot @state)
    (analyzer/remembered-snapshot analyzer snapshot-id)))

(defn- read-commit
  "Promise of the commit's snapshot. One read with an older configuration
  is read again."
  [{:keys [analyzer state] :as session} sha]
  (let [configuration (:configuration @state)
        commit (or (some #(when (= sha (:sha %)) %) (get-in @state [:history :commits]))
                   {:sha sha})]
    (task/then (analyzer/analyze-commit analyzer configuration commit)
               (fn [{:keys [snapshot]}]
                 (if (identical? configuration (:configuration @state))
                   snapshot
                   (do (analyzer/forget-snapshots! analyzer)
                       (read-commit session sha)))))))

(defn- snapshot-task [session snapshot-id]
  (let [at-hand (snapshot-at-hand session snapshot-id)]
    (if (or at-hand (= :working-tree snapshot-id))
      (task/resolved at-hand)
      (read-commit session snapshot-id))))

(defn- choose-commit! [{:keys [commit-reads] :as session} chosen]
  (commit-reads/choose! commit-reads
                        {:at-hand #(snapshot-at-hand session %)
                         :read! #(read-commit session %)
                         :show! (fn [snapshot]
                                  (post-snapshot! session snapshot)
                                  (common/post-status! session nil nil))
                         :failed! (fn [sha error]
                                    (common/post-status! session nil nil)
                                    (common/post-notice! session (str "CodeCloud could not read that commit: " (task/error-text error)))
                                    (common/post! session (protocol/message :host/snapshot-unread {:snapshot-id sha})))}
                        chosen))

(defmethod common/handle-message :view/select-snapshot [{:keys [state] :as session} {:keys [snapshot-id next-id whole?]}]
  (when whole? (swap! state dissoc :held-snapshots))
  (if (= :working-tree snapshot-id)
    (when-let [snapshot (snapshot-at-hand session snapshot-id)]
      (post-snapshot! session snapshot))
    (let [short-sha-length 7]
      (when-not (snapshot-at-hand session snapshot-id)
        (common/post-status! session (str "Reading commit " (subs snapshot-id 0 (min short-sha-length (count snapshot-id)))) nil))
      (choose-commit! session {:snapshot-id snapshot-id :next-id (when-not (= :working-tree next-id) next-id)}))))

(defmethod common/handle-message :view/request-sources [{:keys [analyzer host root-directory state] :as session} {:keys [snapshot-id namespaces]}]
  (-> (snapshot-task session snapshot-id)
      (task/then (fn [snapshot]
                   (when snapshot
                     (let [open-text (common/unsaved-text-finder (:root-directory session))]
                       ;; Text read now may be newer than the snapshot, so
                       ;; each entry has the key of its text.
                       (task/all (for [{:keys [namespace-id]} namespaces]
                                   (task/then (analyzer/namespace-sources analyzer (:configuration @state) snapshot
                                                                          namespace-id open-text)
                                              (fn [files]
                                                {:namespace-id namespace-id
                                                 :source-key [namespace-id (mapv :content-key files)]
                                                 :files (mapv #(dissoc % :content-key) files)}))))))))
      (task/then (fn [entries]
                   (when (= :working-tree snapshot-id)
                     (agent-edits/remember-texts! host (for [{source-files :files} entries
                                                             {source-path :path :keys [text]} source-files]
                                                         [(files/absolute-path root-directory source-path) text])))
                   (when (seq entries)
                     (common/post! session (protocol/message :host/sources {:snapshot-id snapshot-id :entries entries})))))
      (task/recover (fn [error] (common/log! session (str "Reading sources failed: " (task/error-text error)))))))
