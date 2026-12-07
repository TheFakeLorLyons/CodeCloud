(ns codecloud.vscode.session.editing-messages
  "A session's handlers for editing from the cloud, which are edits,
  formatting, new files, and saving, and its following of documents edited
  elsewhere."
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

(defn- document-message
  "Edits from the view build on the text this sends, under a new epoch."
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

(defn- apply-edit!
  "An edit built on an older epoch was in flight as the view took the
  newer text, so it is dropped, unless the view seems never to have taken
  that text, which then goes to the view again."
  [{:keys [root-directory state] :as session} {edit-range :range :keys [path epoch revision text replaced]}]
  (if (not= epoch (get-in @state [:edits path :epoch] 0))
    (let [in-flight-milliseconds 2000
          sent-at (get-in @state [:edits path :sent-at])]
      (if (and sent-at (< (- (js/Date.now) sent-at) in-flight-milliseconds))
        (task/resolved nil)
        (resend-document! session path)))
    (task/then
     (documents/open-document (path/join root-directory path))
     (fn [document]
       (if (not= replaced (source/normalize-text (documents/text-in-range document edit-range)))
         (common/post! session (document-message session path document))
         (let [;; The cloud reads the code again after twice as long as the
               ;; last reading took, kept within these bounds, so typing
               ;; redraws dependencies at its pauses without a large
               ;; codebase's readings crowding the editor.
               shortest-settle 700
               longest-settle 10000
               edit-settle-milliseconds (min longest-settle (max shortest-settle (* 2 (:analysis-milliseconds @state 0))))]
           (swap! state update-in [:edits path :applying] (fnil inc 0))
           (-> (documents/replace-range! document edit-range (cond-> text
                                                          (documents/crlf-document? document) (string/replace "\n" "\r\n")))
               (task/recover (fn [_error] false))
               (task/then (fn [applied?]
                            (swap! state update-in [:edits path :applying] dec)
                            (if applied?
                              (do (common/post! session (protocol/message :host/edited
                                                                   {:path path
                                                                    :revision revision
                                                                    :content-key (files/content-key (documents/document-text document))
                                                                    :dirty? (documents/document-dirty? document)}))
                                  (common/debounce! session :analyze edit-settle-milliseconds #(snapshots/analyze! session)))
                              (common/post! session (document-message session path document))))))))))))

(defmethod common/handle-message :view/edit [session message]
  (common/in-turn! session #(apply-edit! session message)))

(defn- clojure-formatter?
  "True when Calva, whose formatter follows the project's cljfmt
  settings, formats Clojure in this VS Code."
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
    ;; In turn, so the document holds every edit sent before; a document
    ;; holding other text leaves the formatter out.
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
                       (let [relative (string/replace (path/normalize (string/trim typed)) "\\" "/")
                             [text line column] (new-file/starting-text (:working-snapshot @state) relative)
                             absolute (files/absolute-path root-directory relative)]
                         ;; Known before the watcher hears of it, the file's text
                         ;; shows no change for the hub to credit to an agent.
                         (agent-edits/remember-texts! host [[absolute text]])
                         (task/then (files/write-text absolute text)
                                    (fn [_]
                                      (common/log! session (str "Made " relative))
                                      (if (and (:analyzed? (catalog/language-by-name relative))
                                               ((analyzer/wanted-path-predicate (:configuration @state)) relative))
                                        (do (common/post! session (protocol/message :host/created {:path relative :line line :column column}))
                                            (snapshots/analyze! session))
                                        ;; A file the cloud leaves out, or shows read-only,
                                        ;; opens in an editor instead.
                                        (editors/show-text-document! absolute (inc line) (inc column) (panels/panel-view-column panel)))))))))
        (task/recover (fn [error] (common/post-notice! session (str "CodeCloud could not make the file: " (task/error-text error))))))))

(defmethod common/handle-message :view/save [{:keys [root-directory] :as session} {:keys [path]}]
  (common/in-turn! session
                   (fn []
                     (-> (documents/open-document (path/join root-directory path))
                         (task/then documents/save-document!)
                         (task/then (fn [saved?]
                                      (when-not saved?
                                        (common/post-notice! session (str "VS Code did not save " path ". When the file changed on disk "
                                                                          "meanwhile, VS Code's notice offers to compare the two or overwrite it.")))))
                         (task/recover (fn [error] (common/post-notice! session (str "Saving " path " failed: " (task/error-text error)))))))))

(defn applying-edit?
  "True while this session applies an edit from its view to the file at
  `file-path`."
  [{:keys [root-directory state]} file-path]
  (let [relative (string/replace (path/relative root-directory file-path) "\\" "/")]
    (pos? (get-in @state [:edits relative :applying] 0))))

(defn- edited-path [{:keys [root-directory state]} document]
  (let [relative (string/replace (path/relative root-directory (documents/document-path document)) "\\" "/")]
    (when (contains? (:edits @state) relative) relative)))

(defn follow-edited-document!
  "Keeps the view in step with a document it edits, sending the new text
  after a change from elsewhere, and whether it is unsaved after a save
  or a return to the saved text. The view's own edits report themselves."
  [{:keys [state] :as session} document text-changed?]
  (when-let [path (edited-path session document)]
    (cond
      (pos? (get-in @state [:edits path :applying] 0)) nil
      text-changed? (common/post! session (document-message session path document))
      :else (common/post! session (protocol/message :host/dirty {:path path :dirty? (documents/document-dirty? document)})))))
