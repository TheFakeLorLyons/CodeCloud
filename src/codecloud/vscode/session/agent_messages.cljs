(ns codecloud.vscode.session.agent-messages
  "A session's messages for agents and the model of one's own."
  (:require [codecloud.io.files :as files]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agents :as agents]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.assistant-host :as assistant-host]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.pty :as pty]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.settings :as settings]))

(defn presence-message
  "Paths become relative to the cloud's folder. What lies outside goes, but
  its agents stay listed."
  [{:keys [root-directory]} {:keys [agents pins]}]
  (let [relative (fn [file-path]
                   (some->> file-path (files/path-within root-directory) not-empty))
        within (fn [entries]
                 (into [] (keep (fn [entry] (some->> (relative (:path entry)) (assoc entry :path)))) entries))]
    (protocol/message :host/presence
                      {:agents (mapv (fn [agent]
                                       (-> agent
                                           (update :place (fn [place] (some->> (relative (:path place)) (assoc place :path))))
                                           (update :tour (fn [tour-file] (some-> tour-file relative)))
                                           (update :reads within)
                                           (update :changes within)))
                                     agents)
                       :pins (within pins)})))

(defn assistant-context [{:keys [host chat cloud-file] :as session}]
  {:host host
   :chat chat
   :post! #(common/post! session %)
   :cloud-name (clouds/cloud-name cloud-file)})

(defn- request-for
  "What `agents/connect-running!` takes, for the agent in shell tab `tab`."
  [session {agent-name :agent :keys [tab]}]
  {:running {:agent agent-name :folder (pty/folder session tab)}
   :hub-command! (fn [text]
                   (common/post! session (protocol/message :host/hub-command {:agent agent-name :tab tab :text text :at (js/Date.now)})))})

(defmethod common/handle-message :view/connect-agent [{:keys [host] :as session} {:keys [prompt running]}]
  (agents/connect-agent! host (merge {:prompt prompt} (when running (request-for session running)))))

(defmethod common/handle-message :view/connect-running [{:keys [host] :as session} running]
  (agents/connect-running! host (request-for session running)))

(defmethod common/handle-message :view/copy [_session {:keys [text]}]
  (prompts/write-clipboard! text))

(defmethod common/handle-message :view/agents-reporting [_session {:keys [level]}]
  (settings/save-agents-reporting! level))

(defmethod common/handle-message :view/agents-wavescope-bands [_session {:keys [bands]}]
  (settings/save-agents-wavescope-bands! bands))

(defmethod common/handle-message :view/listen-on-tours [_session {:keys [listen?]}]
  (settings/save-listen-on-tours! listen?))

(defmethod common/handle-message :view/dismiss-pin [{:keys [host]} {:keys [pin-id]}]
  (agents/dismiss-pin! host pin-id))

(defmethod common/handle-message :view/assistant-ask [session message]
  (assistant-host/ask! (assistant-context session) message))

(defmethod common/handle-message :view/assistant-stop [session _message]
  (assistant-host/stop! (assistant-context session)))

(defmethod common/handle-message :view/assistant-model [{:keys [host]} _message]
  (assistant-host/choose-model! host))

(defmethod common/handle-message :view/focus [{:keys [host root-directory state]} {:keys [editing] :as report}]
  (let [previous (:editing (:focus @state))
        now (js/Date.now)]
    (swap! state assoc :focus (assoc report :at now))
    ;; Only when the editing caret itself moved, or the view's other changes
    ;; would undo a caret moved since in an editor.
    (when (and editing (not= (dissoc editing :namespace-id) (dissoc previous :namespace-id)))
      (agents/record-caret! host {:file (files/absolute-path root-directory (:path editing))
                                  :line (:line editing)
                                  :column (:column editing)
                                  :anchor-line (:anchor-line editing)
                                  :anchor-column (:anchor-column editing)
                                  :source :cloud
                                  :at now}))))

(defn follow-agents! [{:keys [host state] :as session}]
  (add-watch (:agent-summary host) state
             (fn [_key _reference previous current]
               (when (and (not= previous current) (:ready? @state))
                 (common/post! session (protocol/message :host/agents current)))))
  (api/disposable #(remove-watch (:agent-summary host) state)))

(defn follow-presence! [{:keys [host state] :as session}]
  (let [watch-key [state :presence]
        settle-milliseconds 120]
    (add-watch (:presence-summary host) watch-key
               (fn [_key _reference previous current]
                 (when (and (not= previous current) (:ready? @state))
                   (common/debounce! session :presence settle-milliseconds
                                     #(common/post! session (presence-message session @(:presence-summary host)))))))
    (api/disposable #(remove-watch (:presence-summary host) watch-key))))

(defn follow-assistant! [{:keys [host state] :as session}]
  (let [watch-key [state :assistant]]
    (add-watch (:assistant-settings host) watch-key
               (fn [_key _reference previous current]
                 (when (and (not= previous current) (:ready? @state))
                   (assistant-host/announce! (assistant-context session)))))
    (api/disposable #(remove-watch (:assistant-settings host) watch-key))))
