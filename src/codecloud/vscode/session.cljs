(ns codecloud.vscode.session
  "One open cloud: its panel, analyzer, and lifetime. Namespaces under this
  one add methods to codecloud.vscode.session.common/handle-message."
  (:require [clojure.string :as string]
            [codecloud.io.analyzer :as analyzer]
            [codecloud.io.commit-reads :as commit-reads]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.config :as config]
            [codecloud.model.ignored :as ignored]
            [codecloud.model.source :as source]
            [codecloud.presentation.switches :as switches]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.theme :as theme]
            [codecloud.vscode.assistant-host :as assistant-host]
            [codecloud.vscode.calva :as calva]
            [codecloud.vscode.capabilities :as capabilities]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.editor-languages :as editor-languages]
            [codecloud.vscode.editor-theme :as editor-theme]
            [codecloud.vscode.editor-zoom :as editor-zoom]
            [codecloud.vscode.repl-host :as repl-host]
            [codecloud.vscode.session.agent-messages :as agent-messages]
            [codecloud.vscode.session.ask-messages]
            [codecloud.vscode.session.choice-messages :as choice-messages]
            [codecloud.vscode.session.command-messages :as command-messages]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.editing-messages :as editing-messages]
            [codecloud.vscode.session.model-messages :as model-messages]
            [codecloud.vscode.session.repl-messages :as repl-messages]
            [codecloud.vscode.session.snapshots :as snapshots]
            [codecloud.vscode.session.tab-messages :as tab-messages]
            [codecloud.vscode.session.tour-messages :as tour-messages]
            [codecloud.vscode.session.window-messages :as window-messages]
            [codecloud.vscode.settings :as settings]
            [codecloud.vscode.shells :as shells]
            [codecloud.vscode.tours :as tours]
            [codecloud.vscode.webview :as webview]
            ["path" :as path]))

(defn preference-key [cloud-file preference]
  (str "codecloud." (name preference) ":" (clouds/comparison-path cloud-file)))

(def ^:private cloud-preferences
  "Remembered for each cloud."
  [:view-filter :arrangement :header-mode :color-layers :color-overrides :spread :windows :grid :shown-ignored
   :tour-places])

(def ^:private viewer-preferences
  "Remembered for every cloud."
  (into [:display-mode :repl-geometry :left-repl-geometry :dock :left-dock :board-split] (keys switches/starting)))

(defn- viewer-preference-key [preference]
  (str "codecloud." (name preference)))

(defn- init-message [{:keys [host cloud-file] :as session}]
  (let [described-spaces (settings/spaces)]
    (protocol/message :host/init
                      (into {:settings {:zoom-out-threshold (settings/zoom-out-threshold)
                                        :terminal-font (theme/terminal-font)
                                        :editor-colors? (settings/editor-colors?)
                                        :definition-preview? (settings/definition-preview?)
                                        :toolbar-colors (settings/toolbar-colors)
                                        :page-commands (settings/page-commands)
                                        :featured-commands (command-messages/featured-commands)
                                        :tour-guide (tours/guide-file host)
                                        ;; As in VS Code's Clojure editors, Calva's
                                        ;; settings included.
                                        :pairs-brackets? (not= "never" (theme/editor-setting "clojure" "autoClosingBrackets"
                                                                                             "languageDefined"))}
                             :theme-kind (theme/theme-kind)
                             :sky-mode (settings/sky-mode described-spaces)
                             :simple-color (settings/simple-color)
                             :spaces described-spaces
                             :cloud-name (clouds/cloud-name cloud-file)
                             :editor-font (theme/editor-font (or (editors/editor-language-id) "clojure"))
                             :sessions (repl-messages/session-tabs session)
                             :intents capabilities/intents
                             :editor-languages (editor-languages/view-languages)}
                            (concat (for [preference viewer-preferences]
                                      [preference (configuration/remembered (:global-state host) (viewer-preference-key preference))])
                                    (for [preference cloud-preferences]
                                      [preference (configuration/remembered (:workspace-state host) (preference-key cloud-file preference))]))))))

;; Editor colors

(defn- send-code-colors!
  "Only the latest of overlapping reads counts."
  [{:keys [state] :as session}]
  (let [read-number (:code-color-reads (swap! state update :code-color-reads (fnil inc 0)))]
    (task/then (editor-theme/read-code-colors (or (editors/editor-language-id) "clojure"))
               (fn [code-colors]
                 (when (= read-number (:code-color-reads @state))
                   (common/post! session (protocol/message :host/editor-colors {:code-colors code-colors})))))))

(defn resend-init! [session]
  (when (:ready? @(:state session))
    (common/post! session (init-message session))))

(defn deliver-arrival!
  "Waits until the view is ready. With :tour?, the tour at :path starts."
  [{:keys [state] :as session} {:keys [path tour?] :as arrival}]
  (cond
    (not (:ready? @state)) (swap! state assoc :pending-arrival arrival)
    tour? (tour-messages/open-tour! session path)
    :else (common/post! session (protocol/message :host/arrive arrival))))

(defn- cloud-problems
  "{relative-path problems}."
  [{:keys [root-directory]}]
  (into {}
        (keep (fn [[file-path problems]]
                (when-let [relative (files/path-within root-directory file-path)]
                  [relative problems])))
        (folders/diagnostics)))

(defn- post-problems! [{:keys [state] :as session}]
  (let [problems (cloud-problems session)]
    (when (and (:ready? @state) (not= problems (:posted-problems @state)))
      (swap! state assoc :posted-problems problems)
      (common/post! session (protocol/message :host/diagnostics {:files problems})))))

;; Messages from the view

(defmethod common/handle-message :view/ready [{:keys [state host] :as session} _message]
  ;; A new view knows no epochs, so each starts over.
  (swap! state #(-> %
                    (assoc :ready? true)
                    (dissoc :held-snapshots)
                    (update :edits update-vals (fn [entry] (dissoc entry :epoch :sent-at)))))
  (common/post! session (init-message session))
  (send-code-colors! session)
  (doseq [tab (keys @(:repls session))]
    (repl-host/announce! (repl-messages/repl-context session tab)))
  (doseq [tab (keys @(:calva-tabs session))]
    (repl-messages/with-calva-tab session tab calva/announce!))
  (shells/announce! (repl-messages/shell-context session))
  (common/post! session (protocol/message :host/agents @(:agent-summary host)))
  (common/post! session (agent-messages/presence-message session @(:presence-summary host)))
  (assistant-host/announce! (agent-messages/assistant-context session))
  (tab-messages/send-tabs! session)
  ;; A new view gives no tour.
  (tour-messages/close-tour! session)
  (tour-messages/send-tours! session)
  (if-let [configuration (:configuration @state)]
    (do (common/post! session (snapshots/views-message configuration))
        (when-let [snapshot (:working-snapshot @state)]
          (snapshots/post-snapshot! session snapshot))
        (when-let [history (:history @state)]
          (common/post! session (protocol/message :host/history history))))
    (snapshots/load-configuration! session))
  (when-let [arrival (:pending-arrival @state)]
    (swap! state dissoc :pending-arrival)
    (deliver-arrival! session arrival))
  (swap! state dissoc :posted-problems)
  (post-problems! session))

(defn- location-uri
  "Promise of what the editor opens. Falls back to the file as it is now,
  and says so."
  [{:keys [root-directory] :as session} {:keys [path uri snapshot-id]}]
  (let [uri-now (if uri (api/parsed-uri uri) (api/file-uri (path/resolve root-directory path)))]
    (if snapshot-id
      (task/then (folders/git-api)
                 (fn [git]
                   (or (folders/uri-at-commit git uri-now snapshot-id)
                       (do (common/post-notice! session "This is the file as it is now. VS Code's Git extension opens earlier versions, and it is off or does not know this folder.")
                           uri-now))))
      (task/resolved uri-now))))

(defmethod common/handle-message :view/open-location [{:keys [panel] :as session} {:keys [path line column] :as location}]
  (-> (location-uri session location)
      (task/then #(editors/show-document-at! % (or line 1) (or column 1) (panels/panel-view-column panel)))
      (task/then (fn [_] (editor-zoom/hint-way-back!)))
      (task/recover (fn [error] (common/post-notice! session (str "CodeCloud could not open " path ": " (task/error-text error)))))))

(defmethod common/handle-message :view/save-preference [{:keys [host cloud-file] :as session} {preference :key :keys [value]}]
  (cond
    (= :sky-mode preference) (settings/save-sky-mode! value)
    (= :simple-color preference) (settings/save-simple-color! value)
    (= :editor-colors? preference) (settings/save-editor-colors! value)
    (= :definition-preview? preference) (settings/save-definition-preview! value)
    (= :toolbar-colors preference) (settings/save-toolbar-colors! value)
    (some #{preference} viewer-preferences) (configuration/remember! (:global-state host) (viewer-preference-key preference) value)
    (= :shown-ignored preference) (let [shown (ignored/chosen-paths value)]
                                    (configuration/remember! (:workspace-state host) (preference-key cloud-file preference) shown)
                                    (snapshots/show-ignored! session shown))
    (some #{preference} cloud-preferences) (configuration/remember! (:workspace-state host) (preference-key cloud-file preference) value)
    :else (common/log! session (str "Ignored the preference " preference))))

(defmethod common/handle-message :view/save-view [{:keys [document] :as session} {view-name :name :keys [selection]}]
  (let [current-text (source/normalize-text (documents/document-text document))
        {:keys [span text replaced? error]} (config/view-edit current-text view-name selection)]
    (if error
      (common/post-notice! session error)
      (-> (documents/replace-ranges! [[document span text]])
          (task/then (fn [applied?] (and applied? (documents/save-document! document))))
          (task/then (fn [saved?]
                       (common/post-notice! session (if saved?
                                               (str (if replaced? "Replaced" "Saved") " the view " (pr-str view-name) " in the cloud file.")
                                               "VS Code did not save the view."))))
          (task/recover (fn [error] (common/post-notice! session (str "Saving the view failed: " (task/error-text error)))))))))

(defn catch-up!
  "Resolves once the view has handled what reached it, or at once when the
  cloud isn't in front."
  [{:keys [panel state] :as session}]
  (if (and (:ready? @state) (panels/panel-active? panel))
    (js/Promise. (fn [fulfill _reject]
                   (swap! state update :catching-up conj fulfill)
                   (common/post! session (protocol/message :host/catch-up {}))))
    (task/resolved nil)))

(defmethod common/handle-message :view/caught-up [{:keys [state]} _message]
  (let [waiting (:catching-up @state)]
    (swap! state dissoc :catching-up)
    (doseq [fulfill! waiting]
      (fulfill! nil))))

(defmethod common/handle-message :view/log [session {:keys [message]}]
  (common/log! session message))

;; Lifetime

(defn- same-path? [first-path second-path]
  (= (clouds/comparison-path first-path) (clouds/comparison-path second-path)))

(defn- soon!
  "Once nothing more has come for `work-key`."
  [session work-key act!]
  (let [settle-milliseconds 300]
    (common/debounce! session work-key settle-milliseconds act!)))

(declare stop!)

(defn- follow-panel! [{:keys [host document panel state] :as session}]
  [(panels/on-panel-message! panel (fn [text]
                                     (when-let [message (protocol/decode text)]
                                       (common/handle-message session message))))
   (panels/on-panel-dispose! panel #(stop! session))
   (panels/on-panel-view-state! panel (fn [changed-panel]
                                        (when (panels/panel-active? changed-panel)
                                          (reset! (:active-session host) session)
                                          (panels/keep-preview-tab! changed-panel document))
                                        ;; Back in view after the cloud opened a file, the
                                        ;; view draws back from that page.
                                        (let [visible? (panels/panel-visible? changed-panel)]
                                          (when (and visible? (not (:visible? @state)))
                                            (common/post! session (protocol/message :host/shown {})))
                                          (swap! state assoc :visible? visible?))))])

(defn- follow-settings! [{:keys [state] :as session}]
  (let [recolor-code! #(soon! session :code-colors (fn [] (send-code-colors! session)))]
    [(theme/on-theme-change! (fn [theme-kind]
                               (common/post! session (protocol/message :host/theme {:theme-kind theme-kind}))
                               (window-messages/resend-previews! session)
                               (recolor-code!)))
     (configuration/on-settings-change! (fn [affects?]
                                          (when (:ready? @state)
                                            (when (some affects? ["codecloud" "editor" "terminal.integrated.fontFamily"
                                                                  "terminal.integrated.fontSize"])
                                              (common/post! session (init-message session)))
                                            (when (some affects? ["workbench" "editor" "window"])
                                              (recolor-code!)))))]))

(defn- follow-documents!
  "Of the code, and those that set the cloud up: its own file and deps.edn."
  [{:keys [cloud-file root-directory] :as session}]
  (let [reload! #(soon! session :configuration (fn [] (snapshots/load-configuration! session)))]
    [(documents/on-document-change! (fn [changed text-changed?]
                                      (if (same-path? (documents/document-path changed) cloud-file)
                                        (when-not (documents/document-dirty? changed) (reload!))
                                        (editing-messages/follow-edited-document! session changed text-changed?))))
     (documents/on-document-edit! (fn [_changed {:keys [reason]}] (choice-messages/notice-undo! session (= :undo reason))))
     (documents/on-document-save! (fn [saved]
                                    (editing-messages/follow-edited-document! session saved false)
                                    (when (same-path? (documents/document-path saved) (path/join root-directory "deps.edn"))
                                      (reload!))))]))

(defn- follow-problems! [session]
  [(folders/on-diagnostics-change! #(soon! session :problems (fn [] (post-problems! session))))])

(defn- follow-commits!
  "One leaves the files alone but settles their changes."
  [{:keys [host root-directory state] :as session}]
  (when-let [git @(:git host)]
    [(folders/watch-head! git
                          (fn [repository-root] (some? (files/path-within repository-root root-directory)))
                          #(soon! session :history (fn []
                                                     (snapshots/load-history! session)
                                                     (when (:configuration @state)
                                                       (snapshots/analyze! session)))))]))

(defn- analyzer-for
  "Shared by every panel on the cloud file."
  [{:keys [sessions git extension-uri]} cloud-file root-directory]
  (or (some :analyzer (get @sessions (clouds/comparison-path cloud-file)))
      (analyzer/create-analyzer {:root-directory root-directory
                                 :git-executable (folders/git-path @git)
                                 :bundle-directory (api/uri-path (api/child-uri extension-uri "dist"))})))

(defn- register! [{:keys [host cloud-file] :as session}]
  (let [cloud-key (clouds/comparison-path cloud-file)]
    (swap! (:sessions host) update cloud-key (fnil conj #{}) session)
    (when-let [arrival (get @(:pending-arrivals host) cloud-key)]
      (swap! (:pending-arrivals host) dissoc cloud-key)
      (deliver-arrival! session arrival))))

(defn- unregister! [{:keys [host cloud-file] :as session}]
  (swap! (:sessions host) update (clouds/comparison-path cloud-file) disj session)
  (when (= session @(:active-session host))
    (reset! (:active-session host) nil)))

(defn stop!
  "Keeps the conversation with a model for the cloud's next tab."
  [{:keys [host cloud-file chat state disposables] :as session}]
  (swap! state assoc :disposed? true)
  (doseq [[_ timer] (:timers @state)] (js/clearTimeout timer))
  (api/dispose! (:source-watchers @state))
  (api/dispose! @disposables)
  (doseq [tab (keys @(:repls session))]
    (repl-host/close! (repl-messages/repl-context session tab)))
  (doseq [tab (keys @(:calva-tabs session))]
    (repl-messages/with-calva-tab session tab calva/close!))
  (shells/release-all! (repl-messages/shell-context session))
  (window-messages/stop! session)
  (tour-messages/close-tour! session)
  (assistant-host/close! (agent-messages/assistant-context session))
  (swap! (:conversations host) assoc (clouds/comparison-path cloud-file) (assistant-host/conversation-of chat))
  (unregister! session))

(defn- take-kept-conversation!
  "Only one tab gets it."
  [{:keys [conversations]} cloud-file]
  (let [cloud-key (clouds/comparison-path cloud-file)
        [kept] (swap-vals! conversations dissoc cloud-key)]
    (get kept cloud-key)))

(defn start!
  "`panel` is the webview panel VS Code made."
  [host document panel]
  (let [cloud-file (documents/document-path document)
        root-directory (path/dirname cloud-file)
        session {:host host
                 :document document
                 :panel panel
                 :cloud-file cloud-file
                 :root-directory root-directory
                 :analyzer (analyzer-for host cloud-file root-directory)
                 :commit-reads (commit-reads/create)
                 :state (atom {:ready? false :timers {} :visible? true
                               :shown-ignored (ignored/chosen-paths
                                               (configuration/remembered (:workspace-state host) (preference-key cloud-file :shown-ignored)))})
                 :repls (atom {})
                 :calva-tabs (atom {})
                 :shells (shells/create)
                 :chat (assistant-host/create-chat (take-kept-conversation! host cloud-file))
                 :disposables (atom [])}]
    (webview/prepare! panel (:extension-uri host) (distinct [root-directory (window-messages/content-folder session)
                                                                  (model-messages/models-folder host)]))
    (reset! (:disposables session)
            (into []
                  cat
                  [(follow-panel! session)
                   (follow-settings! session)
                   (follow-documents! session)
                   (follow-problems! session)
                   (follow-commits! session)
                   (window-messages/follow-editors! session)
                   (shells/watch! (repl-messages/shell-context session))
                   [(agent-messages/follow-agents! session)
                    (agent-messages/follow-presence! session)
                    (agent-messages/follow-assistant! session)
                    (tab-messages/follow-tabs! session)
                    (tour-messages/follow-tours! session)]]))
    (panels/keep-preview-tab! panel document)
    (when (panels/panel-active? panel)
      (reset! (:active-session host) session))
    (register! session)
    session))

(defn refresh!
  "Reads the configuration and the working tree again."
  [{:keys [state analyzer] :as session}]
  (swap! state assoc :configuration nil)
  (analyzer/forget-work! analyzer)
  (snapshots/load-configuration! session))
