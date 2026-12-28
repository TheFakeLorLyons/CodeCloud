(ns codecloud.vscode.session.repl-messages
  "Messages for REPL tabs, Calva's tab, and shell tabs, and evaluation from
  VS Code's editors."
  (:require [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agents :as agents]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.calva :as calva]
            [codecloud.vscode.editor-evaluation :as editor-evaluation]
            [codecloud.vscode.pty :as pty]
            [codecloud.vscode.repl-host :as repl-host]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.shells :as shells]))

(defn repl-context
  "Makes the REPL when the tab is new."
  [{:keys [host repls root-directory] :as session} tab]
  {:repl (get (swap! repls #(if (contains? % tab) % (assoc % tab (repl-host/create)))) tab)
   :root-directory root-directory
   :post! (fn [message]
            (editor-evaluation/note-reply! (:editor-results host) message)
            (common/post! session (assoc message :tab tab)))
   :read-text (common/text-reader session)})

(defn with-calva-tab
  "Returns nil when `tab` isn't Calva's, else calls `act` with its context
  and returns true."
  [{:keys [host calva-tabs root-directory] :as session} tab act]
  (when-let [calva-state (get @calva-tabs tab)]
    (task/then (vscode-extensions/calva-api)
               (fn [calva-api]
                 (act {:calva calva-state
                       :api calva-api
                       :root-directory root-directory
                       :post! (fn [message]
                                (editor-evaluation/note-reply! (:editor-results host) message)
                                (common/post! session (assoc message :tab tab)))
                       :read-text (common/text-reader session)
                       :interrupt-all! #(api/execute-command "calva.interruptAllEvaluations")})))
    true))

(defn shell-context [{:keys [host shells root-directory] :as session}]
  {:shells shells
   :root-directory root-directory
   :post! #(common/post! session %)
   :agent-command! #(agents/claude-code-command! host %)})

(defmethod common/handle-message :view/repl-connect [{:keys [calva-tabs] :as session} {:keys [tab via] :as message}]
  (if (= :calva via)
    (do (swap! calva-tabs #(if (contains? % tab) % (assoc % tab (calva/create))))
        (with-calva-tab session tab calva/connect!))
    (repl-host/connect! (repl-context session tab) message)))

(defmethod common/handle-message :view/repl-disconnect [session {:keys [tab]}]
  (or (with-calva-tab session tab calva/close!)
      (repl-host/close! (repl-context session tab))))

(defmethod common/handle-message :view/repl-eval [session {:keys [tab] :as message}]
  (or (with-calva-tab session tab #(calva/evaluate! % message))
      (repl-host/evaluate! (repl-context session tab) message)))

(defmethod common/handle-message :view/repl-load-file [session {:keys [tab] :as message}]
  (or (with-calva-tab session tab #(calva/load-file! % message))
      (repl-host/load-file! (repl-context session tab) message)))

(defmethod common/handle-message :view/repl-load-files [session {:keys [tab] :as message}]
  (or (with-calva-tab session tab #(calva/load-files! % message))
      (repl-host/load-files! (repl-context session tab) message)))

(defmethod common/handle-message :view/repl-interrupt [session {:keys [tab]}]
  (or (with-calva-tab session tab calva/interrupt!)
      (repl-host/interrupt! (repl-context session tab))))

(defmethod common/handle-message :view/repl-close [{:keys [repls calva-tabs] :as session} {:keys [tab]}]
  (cond
    (contains? @calva-tabs tab) (do (with-calva-tab session tab calva/close!)
                                    (swap! calva-tabs dissoc tab))
    (contains? @repls tab) (do (repl-host/close! (repl-context session tab))
                               (swap! repls dissoc tab))
    :else (shells/close! (shell-context session) tab)))

(defmethod common/handle-message :view/shell-open [session message]
  (shells/open! (shell-context session) message))

(defmethod common/handle-message :view/shell-run [session message]
  (shells/run-command! (shell-context session) message))

(defmethod common/handle-message :view/shell-input [session message]
  (shells/send-input! (shell-context session) message))

(defmethod common/handle-message :view/shell-interrupt [session message]
  (shells/interrupt! (shell-context session) message))

(defmethod common/handle-message :view/pty-input [session message]
  (pty/write! (shell-context session) message))

(defmethod common/handle-message :view/pty-resize [session message]
  (pty/resize! (shell-context session) message))

(defmethod common/handle-message :view/pty-ack [session message]
  (pty/acknowledge! (shell-context session) message))

(defn session-tabs
  "A reloaded view takes these back."
  [{:keys [repls calva-tabs shells]}]
  (vec (concat (keys @repls) (keys @calva-tabs) (keys @shells))))

(defmethod common/handle-message :view/list-terminals [session _message]
  (common/post! session (protocol/message :host/terminals {:terminals (shells/list-terminals)
                                                   :calva? (vscode-extensions/calva-installed?)})))

(defn evaluate-from-editor!
  "The request goes to the view, which sends it to the REPL tab that evaluates."
  [{:keys [root-directory state] :as session} {:keys [id scope code path start namespace-name]}]
  (let [relative (files/relative-path root-directory path)
        [start-line start-column] start
        page-id (some (fn [[candidate node]] (when (some #(= relative (:path %)) (:files node)) candidate))
                      (:namespaces (:working-snapshot @state)))]
    (common/post! session (protocol/message :host/evaluate {:id id
                                                     :scope scope
                                                     :code code
                                                     :path relative
                                                     :namespace-id page-id
                                                     :namespace-name namespace-name
                                                     :line (inc start-line)
                                                     :column (inc start-column)}))))

(defn interrupt-evaluations! [{:keys [repls calva-tabs] :as session}]
  (doseq [tab (keys @repls)]
    (repl-host/interrupt! (repl-context session tab)))
  ;; Calva stops all its evaluations at once, so one running tab asks.
  (when-let [tab (some (fn [[tab calva-state]] (when (calva/running? calva-state) tab)) @calva-tabs)]
    (with-calva-tab session tab calva/interrupt!)))
