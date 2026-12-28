(ns codecloud.vscode.session.editing-messages
  "Making the cloud's edits, formatting, new files, saving, and following
  documents edited elsewhere."
  (:require [clojure.string :as string]
            [codecloud.io.analyzer :as analyzer]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.new-file :as new-file]
            [codecloud.model.source :as source]
            [codecloud.presentation.clojure-format :as clojure-format]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agent-edits :as agent-edits]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.snapshots :as snapshots]
            ["path" :as path]))

(defn document-message
  "Under a new epoch. The view's later edits build on this text."
  [{:keys [state]} path document]
  (let [epoch (get-in (swap! state update-in [:edits path] #(-> % (update :epoch (fnil inc 0)) (assoc :sent-at (js/Date.now))))
                      [:edits path :epoch])
        text (documents/document-text document)]
    (protocol/message :host/document {:path path
                                      :epoch epoch
                                      :text (source/normalize-text text)
                                      :content-key (files/content-key text)
                                      :dirty? (documents/document-dirty? document)})))

(defn- resend-document! [{:keys [root-directory] :as session} path]
  (task/then (documents/open-document (path/join root-directory path))
             #(common/post! session (document-message session path %))))

(defn analyze-soon!
  "Reads the code again twice as long after the last edit as the last
  reading took, within bounds, so a large codebase's readings never crowd
  the editor."
  [{:keys [state] :as session}]
  (let [shortest-settle 700
        longest-settle 10000]
    (common/debounce! session :analyze
                      (min longest-settle (max shortest-settle (* 2 (:analysis-milliseconds @state 0))))
                      #(snapshots/analyze! session))))

(defn replace-ranges!
  "`replacements` are [path document span text]. A task of whether all were
  made, which are then the cloud's own edits and not followed."
  [{:keys [state]} replacements]
  (let [paths (distinct (map first replacements))
        count-applying! (fn [change]
                          (swap! state update :edits
                                 (fn [entries] (reduce #(update-in %1 [%2 :applying] (fnil change 0)) entries paths))))]
    (count-applying! inc)
    (-> (documents/replace-ranges! (map rest replacements))
        (task/recover (fn [_error] false))
        (task/then (fn [applied?]
                     (count-applying! dec)
                     applied?)))))

(defn edited-message
  "That the view's `revision` is what the document holds."
  [path revision document]
  (protocol/message :host/edited {:path path
                                  :revision revision
                                  :content-key (files/content-key (documents/document-text document))
                                  :dirty? (documents/document-dirty? document)}))

(defn apply-edit!
  "A task of whether it was made. Drops an edit built on an older epoch. If
  the view seems never to have taken the newer text, sends it again."
  [{:keys [root-directory state] :as session} {edit-range :range :keys [path epoch revision text replaced]}]
  (if (not= epoch (get-in @state [:edits path :epoch] 0))
    (let [in-flight-milliseconds 2000
          sent-at (get-in @state [:edits path :sent-at])]
      (task/then (task/resolved (when-not (and sent-at (< (- (js/Date.now) sent-at) in-flight-milliseconds))
                                  (resend-document! session path)))
                 (constantly false)))
    (task/then
     (documents/open-document (path/join root-directory path))
     (fn [document]
       (task/then (task/resolved (when (= replaced (source/normalize-text (documents/text-in-range document edit-range)))
                                   (replace-ranges! session [[path document edit-range text]])))
                  (fn [applied?]
                    (common/post! session (if applied?
                                            (edited-message path revision document)
                                            (document-message session path document)))
                    (when applied?
                      (analyze-soon! session))
                    (boolean applied?)))))))

(defn- clojure-formatter?
  "Calva's follows the project's cljfmt settings."
  []
  (vscode-extensions/calva-active?))

(defmethod common/handle-message :view/format [{:keys [root-directory] :as session} {:keys [path language revision epoch text start-line end-line]}]
  (let [lines (editing-state/text-lines text)
        clojure? (= :clojure language)
        reindented (fn []
                     (let [[first-line last-line] (if start-line [start-line end-line] [0 (dec (count lines))])]
                       (clojure-format/reindent lines first-line first-line last-line)))
        post-formatted! (fn [formatted-text]
                          (common/post! session (protocol/message :host/formatted {:path path :revision revision :epoch epoch
                                                                            :text formatted-text})))]
    ;; In turn, so the document holds every edit sent before. If it holds
    ;; other text, it isn't formatted.
    (common/in-turn! session
                     (fn []
                (-> (documents/open-document (path/join root-directory path))
                    (task/then (fn [document]
                                 (let [document-text (source/normalize-text (documents/document-text document))]
                                   (if (= lines (editing-state/text-lines document-text))
                                     (task/then (documents/format-edits document start-line end-line)
                                                (fn [edits] {:document-lines (string/split document-text #"\n" -1) :edits edits}))
                                     {:edits nil}))))
                    (task/recover (fn [error]
                                    (common/log! session (str "Formatting " path " failed: " (task/error-text error)))
                                    {:edits nil}))
                    (task/then (fn [{:keys [document-lines edits]}]
                                 (post-formatted!
                                  (cond
                                    (seq edits) (string/join "\n" (editing-state/with-edits document-lines edits))
                                    (and (some? edits) (or (not clojure?) (clojure-formatter?))) text
                                    clojure? (string/join "\n" (reindented))
                                    :else text)))))))))

(defmethod common/handle-message :view/new-file [{:keys [host root-directory state panel] :as session} {:keys [directory]}]
  (let [prefix (if (string/blank? directory) "" (str (string/replace directory #"/+$" "") "/"))]
    (-> (prompts/input-box {:title "New File"
                            :prompt "The file's path within the cloud's folder. Folders it names that do not exist yet are made."
                            :placeholder "src/app/new_file.clj"
                            :value prefix
                            :selection [(count prefix) (count prefix)]
                            :validate (fn [typed]
                                        (or (new-file/name-problem typed)
                                            (when (files/path-exists? (files/absolute-path root-directory (string/trim typed)))
                                              "A file of that name is there already.")))})
        (task/then (fn [typed]
                     (when typed
                       (let [relative (source/forward-slashes (path/normalize (string/trim typed)))
                             [text line column] (new-file/starting-text (:working-snapshot @state) relative)
                             absolute (files/absolute-path root-directory relative)]
                         ;; Known before the watcher hears of it, so the hub
                         ;; credits no agent.
                         (agent-edits/remember-texts! host [[absolute text]])
                         (task/then (files/write-text absolute text)
                                    (fn [_]
                                      (common/log! session (str "Made " relative))
                                      (if (and (:analyzed? (catalog/language-by-name relative))
                                               ((analyzer/wanted-path-predicate (:configuration @state)) relative))
                                        (do (common/post! session (protocol/message :host/created {:path relative :line line :column column}))
                                            (snapshots/analyze! session))
                                        ;; A file the cloud leaves out, or shows
                                        ;; read-only, opens in an editor instead.
                                        (editors/show-text-document! absolute (inc line) (inc column) (panels/panel-view-column panel)))))))))
        (task/recover (fn [error] (common/post-notice! session (str "CodeCloud could not make the file: " (task/error-text error))))))))

(defn save-file!
  "Returns a task. Says so when VS Code did not save."
  [{:keys [root-directory] :as session} path]
  (-> (documents/open-document (path/join root-directory path))
      (task/then documents/save-document!)
      (task/then (fn [saved?]
                   (when-not saved?
                     (common/post-notice! session (str "VS Code did not save " path ". When the file changed on disk "
                                                       "meanwhile, VS Code's notice offers to compare the two or overwrite it.")))))
      (task/recover (fn [error] (common/post-notice! session (str "Saving " path " failed: " (task/error-text error)))))))

(defmethod common/handle-message :view/save [session {:keys [path]}]
  (common/in-turn! session #(save-file! session path)))

(defn applying-edit? [{:keys [root-directory state]} file-path]
  (pos? (get-in @state [:edits (files/relative-path root-directory file-path) :applying] 0)))

(defn- edited-path [{:keys [root-directory state]} document]
  (let [relative (files/relative-path root-directory (documents/document-path document))]
    (when (contains? (:edits @state) relative) relative)))

(defn follow-edited-document!
  "Only for changes from elsewhere. The view's own edits report themselves."
  [{:keys [state] :as session} document text-changed?]
  (when-let [path (edited-path session document)]
    (cond
      (pos? (get-in @state [:edits path :applying] 0)) nil
      text-changed? (common/post! session (document-message session path document))
      :else (common/post! session (protocol/message :host/dirty {:path path :dirty? (documents/document-dirty? document)})))))
