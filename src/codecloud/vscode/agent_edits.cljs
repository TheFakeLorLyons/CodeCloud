(ns codecloud.vscode.agent-edits
  "Finds file changes no person made, and hands them to the agent hub to
  credit. They are edits without typing, undo, saving, or a cloud behind
  them, and disk writes no save explains."
  (:require [clojure.string :as string]
            [codecloud.agents.presence :as presence]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.source :as source]
            [codecloud.vscode.agents :as agents]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.clouds :as clouds]
            ["path" :as path]))

(def ^:private most-texts
  "Files whose text is kept, to compare with what they become."
  600)

(defn create []
  (atom {:texts {} :order #queue [] :saving {} :saved {} :waiting {} :learning #{}}))

(defn- path-key [file-path]
  (clouds/comparison-path (path/normalize file-path)))

(defn- known-text [tracker file-path]
  (get-in @tracker [:texts (path-key file-path)]))

(defn- remember!
  "Forgets the file known longest past `most-texts`."
  [tracker file-path text]
  (let [text-key (path-key file-path)]
    (swap! tracker (fn [{:keys [texts order] :as current}]
                     (if (contains? texts text-key)
                       (assoc-in current [:texts text-key] text)
                       (let [grown-order (conj order text-key)
                             overflow (max 0 (- (count grown-order) most-texts))]
                         (assoc current
                                :texts (apply dissoc (assoc texts text-key text) (take overflow grown-order))
                                :order (nth (iterate pop grown-order) overflow))))))))

(defn- forget! [tracker file-path]
  (let [text-key (path-key file-path)]
    (swap! tracker (fn [current]
                     (-> current
                         (update :texts dissoc text-key)
                         (update :order #(into #queue [] (remove #{text-key}) %)))))))

(defn remember-texts!
  "Files already known keep their text, or a change still on its way would be lost."
  [{:keys [agent-edits]} path-texts]
  (doseq [[file-path text] path-texts
          :when (and (string? text) (nil? (known-text agent-edits file-path)))]
    (remember! agent-edits file-path text)))

(defn write-text!
  "A task. For what CodeCloud writes by itself, so that no agent is
  credited with it."
  [{:keys [agent-edits]} file-path text]
  (remember! agent-edits file-path text)
  (swap! agent-edits assoc-in [:saved (path-key file-path)] (js/Date.now))
  (files/write-text file-path text))

(defn- learn-touched-files!
  "An agent often edits a file it has just read, with tools of its own."
  [{:keys [agent-edits]} presence-summary]
  (doseq [file-path (into #{}
                          (comp (mapcat (fn [{:keys [place reads]}] (cons (:path place) (map :path reads))))
                                (remove nil?))
                          (:agents presence-summary))
          :let [text-key (path-key file-path)]
          :when (and (nil? (known-text agent-edits file-path))
                     (not (contains? (:learning @agent-edits) text-key)))]
    (swap! agent-edits update :learning conj text-key)
    (task/then (files/read-text file-path)
               (fn [text]
                 (swap! agent-edits update :learning disj text-key)
                 (when (and text (nil? (known-text agent-edits file-path)))
                   (remember! agent-edits file-path (source/normalize-text text)))))))

(defn- text-lines [text]
  (string/split text #"\n" -1))

(defn- change-between
  "As codecloud.agents.hub/note-change! takes it, or nil. The whole file
  when `before` isn't known."
  [file-path before after]
  (cond
    (nil? before) {:path file-path}
    (= before after) nil
    :else (some-> (presence/line-change (text-lines before) (text-lines after)) (assoc :path file-path))))

(defn- near-caret?
  "Within two lines of the person's caret."
  [document spans]
  (let [reach 2]
    (boolean
     (and (editors/window-focused?)
          (when-let [caret-lines (editors/active-caret-lines document)]
            (some (fn [[first-line last-line]]
                    (some #(<= (- first-line reach) (inc %) (+ last-line reach)) caret-lines))
                  spans))))))

(defn- saving?
  "Formatters edit then, on the person's behalf."
  [tracker text-key now]
  (let [;; VS Code gives save actions a few seconds before it writes.
        save-allowance-milliseconds 5000]
    (when-let [began (get-in @tracker [:saving text-key])]
      (< (- now began) save-allowance-milliseconds))))

(defn- saved-since? [tracker text-key moment]
  (let [{:keys [saving saved]} @tracker]
    (boolean (some #(some-> (get % text-key) (>= moment)) [saving saved]))))

(defn- document-edited!
  "Waits a moment, since VS Code marks a typed document unsaved just after
  the keystroke."
  [{:keys [agent-edits] :as host} cloud-editing? document {:keys [reason spans]}]
  (let [file-path (documents/document-path document)
        text-key (path-key file-path)
        before (known-text agent-edits file-path)
        after (source/normalize-text (documents/document-text document))
        edited-at (js/Date.now)]
    (remember! agent-edits file-path after)
    (when (and (agents/agents-present? host)
               (nil? reason)
               (not (cloud-editing? file-path))
               (not (saving? agent-edits text-key edited-at)))
      (when-let [change (change-between file-path before after)]
        (let [near (near-caret? document spans)
              unsaved (documents/document-dirty? document)
              unsaved-mark-milliseconds 100]
          (js/setTimeout #(when-not (and near (or unsaved
                                                  (documents/document-dirty? document)
                                                  (saved-since? agent-edits text-key edited-at)))
                            (agents/note-change! host change))
                         unsaved-mark-milliseconds))))))

(defn- open-document-at [file-path]
  (let [wanted (path-key file-path)]
    (some #(when (= wanted (path-key (documents/document-path %))) %) (documents/open-documents))))

(defn- follow-disk-change!
  "A save or a reload explains it, and anything else goes to the hub."
  [{:keys [agent-edits] :as host} file-path]
  (let [text-key (path-key file-path)
        recent-save-milliseconds 3000
        saved-at (get-in @agent-edits [:saved text-key])
        document (open-document-at file-path)
        agent-present? (agents/agents-present? host)]
    (cond
      (and saved-at (< (- (js/Date.now) saved-at) recent-save-milliseconds)) (task/resolved nil)
      (and document (not (documents/document-dirty? document))) (task/resolved nil)
      document (task/resolved (when agent-present? (agents/note-change! host {:path file-path})))
      (not (or agent-present? (known-text agent-edits file-path))) (task/resolved nil)
      :else (task/then (files/read-text file-path)
                       (fn [text]
                         (let [before (known-text agent-edits file-path)
                               after (some-> text source/normalize-text)
                               change (cond
                                        (not agent-present?) nil
                                        after (change-between file-path before after)
                                        before (some-> (presence/line-change (text-lines before) []) (assoc :path file-path)))]
                           (if after (remember! agent-edits file-path after) (forget! agent-edits file-path))
                           (when change (agents/note-change! host change))))))))

(defn disk-changed!
  "Waits until the file is quiet, since writers empty a file before they fill it."
  [{:keys [agent-edits] :as host} file-path]
  (let [text-key (path-key file-path)
        settle-milliseconds 200]
    (js/clearTimeout (get-in @agent-edits [:waiting text-key]))
    (swap! agent-edits assoc-in [:waiting text-key]
           (js/setTimeout (fn []
                            (swap! agent-edits update :waiting dissoc text-key)
                            (follow-disk-change! host file-path))
                          settle-milliseconds))))

(defn activate!
  "`cloud-editing?` takes a path. Returns disposables."
  [{:keys [agent-edits presence-summary] :as host} cloud-editing?]
  (let [learn! (fn [document]
                 (remember! agent-edits (documents/document-path document) (source/normalize-text (documents/document-text document))))]
    (doseq [document (documents/open-documents)]
      (learn! document))
    (add-watch presence-summary ::learning (fn [_key _reference previous current]
                                             (when (not= previous current)
                                               (learn-touched-files! host current))))
    [(api/disposable #(remove-watch presence-summary ::learning))
     (documents/on-document-open! learn!)
     (documents/on-document-close! (fn [document]
                                     ;; Closing without saving leaves the file as it was on disk.
                                     (when (documents/document-dirty? document)
                                       (forget! agent-edits (documents/document-path document)))))
     (documents/on-document-edit! (fn [document edit] (document-edited! host cloud-editing? document edit)))
     (documents/on-document-will-save! (fn [document]
                                         (swap! agent-edits assoc-in [:saving (path-key (documents/document-path document))] (js/Date.now))))
     (documents/on-document-save! (fn [document]
                                    (let [text-key (path-key (documents/document-path document))]
                                      (swap! agent-edits #(-> %
                                                              (update :saving dissoc text-key)
                                                              (assoc-in [:saved text-key] (js/Date.now))))
                                      (learn! document))))]))
