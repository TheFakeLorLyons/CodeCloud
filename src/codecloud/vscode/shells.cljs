(ns codecloud.vscode.shells
  "Shell tabs of one cloud: new tabs run in a pseudoterminal through
  codecloud.vscode.pty, and tabs joined to VS Code's terminals run commands
  through shell integration."
  (:require [clojure.string :as string]
            [codecloud.agents.launch :as launch]
            [codecloud.presentation.terminal :as terminal]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.terminals :as terminals]
            [codecloud.vscode.pty :as pty]
            [codecloud.vscode.settings :as settings]))

(defn create
  "The shell tabs of a cloud that has opened none."
  []
  (atom {}))

;; Naming terminals

(defonce ^:private terminal-ids (js/WeakMap.))

(defonce ^:private terminals-named (atom 0))

(defn- terminal-id
  "A lasting id for `terminal`, so the view can name it."
  [terminal]
  (or (.get terminal-ids terminal)
      (let [id (str "terminal-" (swap! terminals-named inc))]
        (.set terminal-ids terminal id)
        id)))

(defn list-terminals
  "The terminals VS Code has open with a shell behind them, each {:id
  :name}."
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

(defn- working-directory
  "Where a tab's terminal works, as shell integration reports it, or else
  the folder the tab opened it in."
  [{joined :terminal :keys [start-directory]}]
  (or (terminals/terminal-cwd joined) start-directory))

(defn- ready!
  "Tells the view a tab's terminal takes commands, saying when its output
  cannot reach the tab."
  [{:keys [shells] :as context} tab]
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
  "Starts Claude Code in VS Code's terminal `joined` and shows it there,
  since the tab reads only lines, and tells the view it started."
  [{:keys [post!]} joined label]
  (let [command (pty/agent-command (terminals/default-shell))]
    (terminals/send-to-terminal! joined command true)
    (terminals/show-terminal! joined)
    (post! (protocol/message :host/agent-launched {:agent (launch/launched-agent command) :terminal label :at (js/Date.now)}))))

(defn- open-in-terminal!
  "Joins tab `tab` to the terminal `terminal` names, or a new one in the
  cloud's folder, telling the view once it takes commands. With
  `start-agent?`, the terminal starts Claude Code and shows."
  [{:keys [shells root-directory] :as context} {:keys [tab start-agent?] terminal-wanted :terminal}]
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
            (start-agent-in-terminal! context joined label))))))

(defn open!
  "Starts tab `tab`'s shell in a pseudoterminal, or joins it to the terminal
  `terminal` names, or a new one when no pseudoterminal starts, telling the
  view once it takes commands. `start-agent?` starts Claude Code."
  [context {terminal-wanted :terminal :as request}]
  (if (and (nil? terminal-wanted) (pty/available))
    (pty/open! context request)
    (open-in-terminal! context request)))

;; Running commands

(defn- mark-running!
  "Notes that request `id` runs in tab `tab`'s terminal, or with
  `running?` false that it ended, unless the tab closed meanwhile."
  [{:keys [shells]} tab id running?]
  (swap! shells (fn [tabs]
                  (if (contains? tabs tab)
                    (update-in tabs [tab :running] (if running? (fnil conj #{}) disj) id)
                    tabs))))

(defn- stream-output!
  "Passes an execution's output to the view as lines for request `id`,
  briefly batched, then reports its end. An unfinished line such as a prompt
  shows after a pause; a full-screen program moves to VS Code's terminal."
  [context tab id execution]
  (let [pause-milliseconds 300
        gather-milliseconds 50
        exit-code-patience-milliseconds 1500
        state (atom {:reader terminal/empty-state :stream-done? false :ended? false :exit-code nil :timer nil :finished? false
                     :redraw-noted? false :gathered "" :gather-timer nil})
        send-gathered! (fn []
                         (let [{:keys [gathered]} @state]
                           (swap! state assoc :gathered "" :gather-timer nil)
                           (when (seq gathered) (post-output! context {:tab tab :id id :text gathered}))))
        send-text! (fn [text]
                     (when (seq text)
                       (swap! state update :gathered str text)
                       (when-not (:gather-timer @state)
                         (swap! state assoc :gather-timer (js/setTimeout send-gathered! gather-milliseconds)))))
        note-redraws! (fn []
                        (when-not (:redraw-noted? @state)
                          (swap! state assoc :redraw-noted? true :reader terminal/empty-state :gathered "")
                          (post-output! context {:tab tab :id id
                                                 :note (str "This program draws over the screen, which the tab shows only line "
                                                            "by line, so VS Code's terminal shows it instead, from now on.")})
                          (some-> (get-in @(:shells context) [tab :terminal]) terminals/show-terminal!)))
        finish! (fn []
                  (let [{:keys [stream-done? ended? exit-code finished?]} @state]
                    (when (and stream-done? ended? (not finished?))
                      (swap! state assoc :finished? true)
                      (mark-running! context tab id false)
                      (js/clearTimeout (:gather-timer @state))
                      (let [{:keys [lines]} (if (:redraw-noted? @state) {:lines ""} (terminal/flush-line (:reader @state)))]
                        (send-text! lines)
                        (send-gathered!)
                        (post-output! context {:tab tab :id id :done? true :exit-code exit-code
                                               :cwd (some-> (get @(:shells context) tab) working-directory)})))))]
    (mark-running! context tab id true)
    (terminals/read-execution! execution
                               (fn [received]
                                 (js/clearTimeout (:timer @state))
                                 (when-not (:redraw-noted? @state)
                                   (let [{:keys [lines redraws?] reader :state} (terminal/feed (:reader @state) received)]
                                     (swap! state assoc :reader reader)
                                     (if redraws?
                                       (note-redraws!)
                                       (send-text! lines)))
                                   (swap! state assoc :timer
                                          (js/setTimeout (fn []
                                                           (when-not (:redraw-noted? @state)
                                                             (let [{:keys [lines] reader :state} (terminal/flush-line (:reader @state))]
                                                               (swap! state assoc :reader reader)
                                                               (send-text! lines))))
                                                         pause-milliseconds))))
                               (fn []
                                 (js/clearTimeout (:timer @state))
                                 (swap! state assoc :stream-done? true)
                                 (finish!)
                                 ;; An exit code that never comes still ends the request.
                                 (js/setTimeout #(do (swap! state assoc :ended? true) (finish!))
                                                exit-code-patience-milliseconds)))
    {:ended! (fn [exit-code]
               (swap! state assoc :ended? true :exit-code exit-code)
               (finish!))}))

(defonce ^:private watched-executions (js/WeakMap.))

(defn- full-screen?
  "True when `command` runs a program that draws over the whole screen,
  one the setting names, such as an editor or an agent."
  [command]
  (let [first-word (first (remove string/blank? (string/split (string/trim (or command "")) #"\s+")))
        program (some-> first-word (string/split #"[/\\]") last (string/replace #"(?i)\.(exe|cmd|bat)$" "") string/lower-case)]
    (contains? (set (map string/lower-case (settings/shell-full-screen-commands))) program)))

(defn run-command!
  "Runs `command` in tab `tab`'s terminal; a program that draws over the
  screen runs in VS Code's terminal. Without shell integration, or during
  another command, it is typed in and the request ends at once."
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
            ((:post! context) (protocol/message :host/agent-launched {:agent agent-name :terminal label :at (js/Date.now)}))))

      (and (terminals/shell-integrated? joined) (empty? running))
      (let [execution (terminals/execute-in-terminal! joined command)]
        (swap! shells update-in [tab :sent] (fnil conj []) command)
        (.set watched-executions execution (stream-output! context tab id execution)))

      :else
      (do (terminals/send-to-terminal! joined command true)
          (post-output! context {:tab tab :id id :done? true})))))

(defn send-input!
  "Types `text` and Enter into tab `tab`'s terminal, as input for the
  command running there."
  [{:keys [shells]} {:keys [tab text]}]
  (when-let [{joined :terminal} (get @shells tab)]
    (when joined
      (terminals/send-to-terminal! joined text true))))

(defonce ^:private panel-commands (atom 0))

(defn- execution-started!
  "Shows in its tab a command typed in VS Code's own terminal panel, in a
  terminal a tab is joined to; commands the tab sent itself are read
  already."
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
  "Tells the view when a command started in any of VS Code's terminals
  starts an agent, so the cloud follows the agent once it connects."
  [{:keys [post!]} open-terminal execution]
  (when-let [agent-name (launch/launched-agent (terminals/execution-command execution))]
    (post! (protocol/message :host/agent-launched {:agent agent-name
                                                   :terminal (terminals/terminal-name open-terminal)
                                                   :at (js/Date.now)}))))

(defn- execution-ended! [execution exit-code]
  (when-let [{:keys [ended!]} (.get watched-executions execution)]
    (ended! exit-code)))

(defn interrupt!
  "Presses Ctrl+C in tab `tab`'s terminal."
  [{:keys [shells] :as context} {:keys [tab] :as request}]
  (if (pty-tab? context tab)
    (pty/interrupt! context request)
    (when-let [{joined :terminal} (get @shells tab)]
      (terminals/send-to-terminal! joined "\u0003" false))))

;; Ending

(defn close!
  "Ends tab `tab`'s shell, or lets go of its terminal, closing it when the
  tab opened it."
  [{:keys [shells] :as context} tab]
  (if (pty-tab? context tab)
    (pty/close! context tab)
    (when-let [{joined :terminal :keys [created?]} (get @shells tab)]
      (swap! shells dissoc tab)
      (when created?
        (terminals/dispose-terminal! joined)))))

(defn release-all!
  "Ends every shell in a pseudoterminal as the cloud closes, and lets go
  of the other tabs' terminals, leaving them open in VS Code's terminal
  panel."
  [{:keys [shells] :as context}]
  (doseq [tab (keys @shells)
          :when (pty-tab? context tab)]
    (pty/close! context tab))
  (reset! shells {}))

(defn announce!
  "Tells the view about every shell tab again, as after it reloaded."
  [{:keys [shells] :as context}]
  (doseq [[tab {:keys [label] :as shell}] @shells]
    (if (:pty shell)
      (pty/announce! context tab)
      (post-status! context tab {:status :ready :label label :cwd (working-directory shell)}))))

(defn watch!
  "Follows VS Code's terminals for this cloud's shell tabs and notes agents
  started in any terminal. Returns the disposables to dispose with the
  cloud."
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
