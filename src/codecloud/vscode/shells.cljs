(ns codecloud.vscode.shells
  "A cloud's shell tabs. New ones run in a pseudoterminal, and ones joined
  to VS Code's terminals go through shell integration."
  (:require [clojure.string :as string]
            [codecloud.agents.launch :as launch]
            [codecloud.io.task :as task]
            [codecloud.presentation.terminal :as terminal]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.terminals :as terminals]
            [codecloud.vscode.pty :as pty]
            [codecloud.vscode.settings :as settings]))

(defn create []
  (atom {}))

;; Naming terminals

(defonce ^:private terminal-ids (js/WeakMap.))

(defonce ^:private terminals-named (atom 0))

(defn- terminal-id
  "Lasting, so the view can name the terminal."
  [terminal]
  (or (.get terminal-ids terminal)
      (let [id (str "terminal-" (swap! terminals-named inc))]
        (.set terminal-ids terminal id)
        id)))

(defn list-terminals
  "[{:id :name}] of those with a shell."
  []
  (into []
        (comp (remove terminals/pseudo-terminal?)
              (map (fn [open-terminal] {:id (terminal-id open-terminal) :name (terminals/terminal-name open-terminal)})))
        (terminals/open-terminals)))

;; Telling the view

(defn- post-status! [{:keys [post!]} tab fields]
  (post! (protocol/message :host/shell-status (assoc fields :tab tab))))

(defn- post-output! [{:keys [post!]} fields]
  (post! (protocol/message :host/shell-output fields)))

(defn- tab-of [{:keys [shells]} open-terminal]
  (some (fn [[tab {joined :terminal}]] (when (identical? joined open-terminal) tab)) @shells))

(defn- working-directory [{joined :terminal :keys [start-directory]}]
  (or (terminals/terminal-cwd joined) start-directory))

(defn- ready! [{:keys [shells] :as context} tab]
  (when-let [{joined :terminal :keys [label] :as shell} (get @shells tab)]
    (let [integrated? (terminals/shell-integrated? joined)]
      (swap! shells assoc-in [tab :integrated?] integrated?)
      (post-status! context tab {:status :ready
                                 :label label
                                 :cwd (working-directory shell)
                                 :message (when-not integrated?
                                            (str "VS Code's shell integration is off in this terminal, so commands run "
                                                 "but their output shows only in VS Code's terminal panel."))}))))

(defn- pty-tab? [{:keys [shells]} tab]
  (some? (get-in @shells [tab :pty])))

(defn- start-agent-in-terminal!
  "Shows the terminal, since the tab only reads lines."
  [{:keys [post! agent-command!]} tab joined label prompt]
  (task/then (agent-command! (terminals/default-shell) prompt)
             (fn [command]
               (terminals/send-to-terminal! joined command true)
               (terminals/show-terminal! joined)
               (post! (protocol/message :host/agent-launched {:agent "Claude Code" :tab tab :terminal label :at (js/Date.now)})))))

(defn- open-in-terminal!
  [{:keys [shells root-directory] :as context} {:keys [tab start-agent? prompt] terminal-wanted :terminal}]
  (let [integration-patience-milliseconds 4000
        existing (when terminal-wanted
                   (some #(when (= terminal-wanted (terminal-id %)) %) (terminals/open-terminals)))
        shell-name (or (terminals/default-shell-name) "Shell")
        joined (or existing (terminals/create-terminal (str "CodeCloud " shell-name) root-directory))
        label (if existing (terminals/terminal-name existing) shell-name)]
    (if (and terminal-wanted (nil? existing))
      (post-status! context tab {:status :failed :message "That terminal has closed."})
      (do (swap! shells assoc tab {:terminal joined :created? (nil? existing) :label label :integrated? false
                                   :start-directory (when (nil? existing) root-directory)})
          (post-status! context tab {:status :starting :label label
                                     :message (if existing (str "Joined the terminal " label ".") (str "Opened a terminal running " shell-name "."))})
          (if (or (terminals/shell-integrated? joined) (not (terminals/shell-integration-supported?)))
            (do (swap! shells assoc-in [tab :phase] :ready)
                (ready! context tab))
            (js/setTimeout #(when (and (contains? @shells tab) (= :starting (get-in @shells [tab :phase] :starting)))
                              (swap! shells assoc-in [tab :phase] :ready)
                              (ready! context tab))
                           integration-patience-milliseconds))
          (when start-agent?
            (start-agent-in-terminal! context tab joined label prompt))))))

(defn open!
  "In a pseudoterminal, else in the terminal the request names, else in a new one."
  [context {terminal-wanted :terminal :as request}]
  (if (and (nil? terminal-wanted) (pty/available))
    (pty/open! context request)
    (open-in-terminal! context request)))

;; Running commands

(defn- mark-running! [{:keys [shells]} tab id running?]
  (swap! shells (fn [tabs]
                  (if (contains? tabs tab)
                    (update-in tabs [tab :running] (if running? (fnil conj #{}) disj) id)
                    tabs))))

;; A stream is a command's output on its way to the view: its :context, its
;; :request, {:tab :id}, and its :state.

(defn- post-gathered! [{:keys [context request state]}]
  (let [{:keys [gathered]} @state]
    (swap! state assoc :gathered "" :gather-timer nil)
    (when (seq gathered)
      (post-output! context (assoc request :text gathered)))))

(defn- gather!
  "Sends together what comes close together."
  [{:keys [state] :as stream} text]
  (let [gather-milliseconds 50]
    (when (seq text)
      (swap! state update :gathered str text)
      (when-not (:gather-timer @state)
        (swap! state assoc :gather-timer (js/setTimeout #(post-gathered! stream) gather-milliseconds))))))

(defn- show-unfinished-line!
  "Such as a prompt, which waits on its line."
  [{:keys [state] :as stream}]
  (let [{:keys [lines] reader :state} (terminal/flush-line (:reader @state))]
    (swap! state assoc :reader reader)
    (gather! stream lines)))

(defn- leave-to-terminal!
  "For a full-screen program."
  [{:keys [context request state]}]
  (swap! state assoc :redraws? true :gathered "")
  (post-output! context (assoc request :note (str "This program draws over the screen, which the tab shows only line by line, "
                                                  "so VS Code's terminal shows it instead, from now on.")))
  (some-> (get-in @(:shells context) [(:tab request) :terminal]) terminals/show-terminal!))

(defn- take-output! [{:keys [state] :as stream} received]
  (js/clearTimeout (:line-timer @state))
  (when-not (:redraws? @state)
    (let [pause-milliseconds 300
          {:keys [lines redraws?] reader :state} (terminal/feed (:reader @state) received)]
      (swap! state assoc :reader reader)
      (if redraws?
        (leave-to-terminal! stream)
        (do (gather! stream lines)
            (swap! state assoc :line-timer (js/setTimeout #(show-unfinished-line! stream) pause-milliseconds)))))))

(defn- finish!
  "Once the output has ended and the exit code has come."
  [{{:keys [shells] :as context} :context {:keys [tab id] :as request} :request :keys [state] :as stream}]
  (let [{:keys [output-ended? exited? exit-code redraws? finished?]} @state]
    (when (and output-ended? exited? (not finished?))
      (swap! state assoc :finished? true)
      (mark-running! context tab id false)
      (js/clearTimeout (:gather-timer @state))
      (when-not redraws?
        (show-unfinished-line! stream))
      (post-gathered! stream)
      (post-output! context (assoc request :done? true :exit-code exit-code :cwd (some-> (get @shells tab) working-directory))))))

(defn- stream-output!
  "Its :exited! takes the exit code."
  [context tab id execution]
  (let [exit-code-patience-milliseconds 1500
        state (atom {:reader terminal/empty-state :gathered ""})
        stream {:context context :request {:tab tab :id id} :state state}
        exited! (fn [exit-code]
                  (swap! state assoc :exited? true :exit-code exit-code)
                  (finish! stream))]
    (mark-running! context tab id true)
    (terminals/read-execution! execution
                               #(take-output! stream %)
                               (fn []
                                 (js/clearTimeout (:line-timer @state))
                                 (swap! state assoc :output-ended? true)
                                 (finish! stream)
                                 (js/setTimeout #(exited! nil) exit-code-patience-milliseconds)))
    {:exited! exited!}))

(defonce ^:private watched-executions (js/WeakMap.))

(defn- full-screen? [command]
  (let [first-word (first (remove string/blank? (string/split (string/trim (or command "")) #"\s+")))
        program (some-> first-word (string/split #"[/\\]") last (string/replace #"(?i)\.(exe|cmd|bat)$" "") string/lower-case)]
    (contains? (set (map string/lower-case (settings/shell-full-screen-commands))) program)))

(defn run-command!
  "Without shell integration, or while a command runs, the line is typed in
  and the request ends at once."
  [{:keys [shells] :as context} {:keys [tab id command]}]
  (let [{joined :terminal :keys [running label]} (get @shells tab)]
    (cond
      (nil? joined)
      (post-output! context {:tab tab :id id :text "This tab has no terminal.\n" :done? true})

      (full-screen? command)
      (do (terminals/send-to-terminal! joined command true)
          (terminals/show-terminal! joined)
          (post-output! context {:tab tab :id id :done? true
                                 :note "This program draws over the screen, so it runs in VS Code's terminal, shown now."})
          (when-let [agent-name (launch/launched-agent command)]
            ((:post! context) (protocol/message :host/agent-launched {:agent agent-name :tab tab :terminal label :at (js/Date.now)}))))

      (and (terminals/shell-integrated? joined) (empty? running))
      (let [execution (terminals/execute-in-terminal! joined command)]
        (swap! shells update-in [tab :sent] (fnil conj []) command)
        (.set watched-executions execution (stream-output! context tab id execution)))

      :else
      (do (terminals/send-to-terminal! joined command true)
          (post-output! context {:tab tab :id id :done? true})))))

(defn send-input! [{:keys [shells]} {:keys [tab text]}]
  (when-let [{joined :terminal} (get @shells tab)]
    (when joined
      (terminals/send-to-terminal! joined text true))))

(defonce ^:private panel-commands (atom 0))

(defn- execution-started!
  "For commands typed in VS Code's own terminal panel."
  [{:keys [shells] :as context} open-terminal execution]
  (when-let [tab (tab-of context open-terminal)]
    (let [command (string/trim (or (terminals/execution-command execution) ""))
          sent (get-in @shells [tab :sent])
          drop-sent! (fn []
                       (let [[before after] (split-with #(not= command (string/trim %)) sent)]
                         (swap! shells assoc-in [tab :sent] (vec (concat before (rest after))))))]
      (cond
        ;; The tab reads its own commands from the execution it started.
        (or (.has watched-executions execution) (some #(= command (string/trim %)) sent)) (drop-sent!)
        :else
        (let [id (str "panel-" (swap! panel-commands inc))]
          (post-output! context {:tab tab :id id :command (or command "")})
          (.set watched-executions execution (stream-output! context tab id execution)))))))

(defn- note-agent-launch!
  "In any terminal, so the cloud can follow the agent."
  [{:keys [post!] :as context} open-terminal execution]
  (when-let [agent-name (launch/launched-agent (terminals/execution-command execution))]
    (post! (protocol/message :host/agent-launched {:agent agent-name
                                                   :tab (tab-of context open-terminal)
                                                   :terminal (terminals/terminal-name open-terminal)
                                                   :at (js/Date.now)}))))

(defn- execution-ended! [execution exit-code]
  (when-let [{:keys [exited!]} (.get watched-executions execution)]
    (exited! exit-code)))

(defn interrupt! [{:keys [shells] :as context} {:keys [tab] :as request}]
  (if (pty-tab? context tab)
    (pty/interrupt! context request)
    (when-let [{joined :terminal} (get @shells tab)]
      (terminals/send-to-terminal! joined "\u0003" false))))

;; Ending

(defn close!
  "Closes the terminal only when the tab opened it."
  [{:keys [shells] :as context} tab]
  (if (pty-tab? context tab)
    (pty/close! context tab)
    (when-let [{joined :terminal :keys [created?]} (get @shells tab)]
      (swap! shells dissoc tab)
      (when created?
        (terminals/dispose-terminal! joined)))))

(defn release-all!
  "Terminals joined to stay open in VS Code."
  [{:keys [shells] :as context}]
  (doseq [tab (keys @shells)
          :when (pty-tab? context tab)]
    (pty/close! context tab))
  (reset! shells {}))

(defn announce!
  "For a reloaded view."
  [{:keys [shells] :as context}]
  (doseq [[tab {:keys [label] :as shell}] @shells]
    (if (:pty shell)
      (pty/announce! context tab)
      (post-status! context tab {:status :ready :label label :cwd (working-directory shell)}))))

(defn watch!
  "Returns disposables."
  [{:keys [shells] :as context}]
  (remove nil?
          [(terminals/on-shell-integration-change! (fn [open-terminal]
                                                     (when-let [tab (tab-of context open-terminal)]
                                                       (when-not (get-in @shells [tab :integrated?])
                                                         (swap! shells assoc-in [tab :phase] :ready)
                                                         (ready! context tab)))))
           (terminals/on-shell-execution-start! (fn [open-terminal execution]
                                                  (execution-started! context open-terminal execution)
                                                  (note-agent-launch! context open-terminal execution)))
           (terminals/on-shell-execution-end! (fn [_terminal execution exit-code] (execution-ended! execution exit-code)))
           (terminals/on-terminal-close! (fn [open-terminal]
                                           (when-let [tab (tab-of context open-terminal)]
                                             (swap! shells dissoc tab)
                                             (post-status! context tab {:status :closed :message "The terminal closed."}))))]))
