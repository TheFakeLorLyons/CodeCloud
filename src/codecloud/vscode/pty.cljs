(ns codecloud.vscode.pty
  "Shells in pseudoterminals run with VS Code's node-pty, so they behave as
  in its terminal without native code of CodeCloud's own. Output is batched,
  held back while the view catches up, and its tail kept for reloads."
  (:require [clojure.string :as string]
            [codecloud.agents.launch :as launch]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.terminals :as terminals]
            [codecloud.vscode.settings :as settings]
            ["module" :as node-module]
            ["path" :as path]))

;; VS Code's node-pty

(defonce ^:private loaded (atom nil))

(defn- load-node-pty
  "VS Code's node-pty, found from the folder VS Code runs from, as its
  own modules find it, else in the folders VS Code has kept it in, or nil
  when VS Code names no such folder."
  []
  (let [root (api/app-root)
        attempt (fn [load] (try (load) (catch :default _error nil)))]
    (when (and (string? root) (seq root))
      (or (attempt #((node-module/createRequire (path/join root "package.json")) "node-pty"))
          (some (fn [folder]
                  (attempt #(let [module-path (path/join root folder "node-pty")]
                              ((node-module/createRequire module-path) module-path))))
                ["node_modules" "node_modules.asar.unpacked" "node_modules.asar"])))))

(defn available
  "VS Code's node-pty, loaded once, or nil when this VS Code keeps it where
  the extension cannot reach it, and shell tabs read lines through VS
  Code's terminals instead."
  []
  (when (nil? @loaded)
    (reset! loaded (or (load-node-pty) false)))
  (or @loaded nil))

;; Starting a shell

(defn- windows? []
  (= "win32" (.-platform js/process)))

(defn- shell-launch
  "The shell VS Code's terminals start and its arguments: those of VS
  Code's default terminal profile when it names some, a login shell on
  macOS, as VS Code starts there, and else none."
  []
  (let [platform (case (.-platform js/process) "win32" "windows" "darwin" "osx" "linux")
        profile-name (configuration/setting "terminal.integrated" (str "defaultProfile." platform) nil)
        profile (get (configuration/data-setting "terminal.integrated" (str "profiles." platform)) profile-name)
        arguments (get profile "args")
        shell (or (terminals/default-shell)
                  (if (windows?) "powershell.exe" (or (.. js/process -env -SHELL) "/bin/sh")))]
    {:file shell
     :arguments (cond
                  (sequential? arguments) (vec arguments)
                  (string? arguments) [arguments]
                  (= "osx" platform) ["-l"]
                  :else [])
     :environment (when (map? (get profile "env")) (get profile "env"))}))

(defn- shell-environment
  "The host's environment for a shell, without the variables VS Code sets
  for its own processes, and with TERM, COLORTERM, and TERM_PROGRAM, as VS
  Code's terminal sets them."
  [extra]
  (let [internal #"^(ELECTRON_.+|VSCODE_(?!SHELL_LOGIN).+|SNAP|SNAP_.*|GDK_PIXBUF_.+)$"
        ;; The extension host's environment need not be a plain object,
        ;; so its variables are read by name.
        ^js environment (.-env js/process)
        inherited (into {}
                        (keep (fn [variable]
                                (when-not (re-matches internal variable)
                                  [variable (aget environment variable)])))
                        (js-keys environment))]
    (clj->js (merge inherited
                    {"TERM" "xterm-256color"
                     "COLORTERM" "truecolor"
                     "TERM_PROGRAM" "vscode"
                     "TERM_PROGRAM_VERSION" (api/vscode-version)}
                    (when (and (not (windows?)) (string/blank? (get inherited "LANG")))
                      {"LANG" "en_US.UTF-8"})
                    extra))))

(defn agent-command
  "How the shell `shell-file` runs Claude Code: the command the setting
  names, quoted when its path holds spaces, with PowerShell's call
  operator before a quoted path."
  [shell-file]
  (let [command (settings/agents-claude-command)
        powershell? (re-find #"(?i)(pwsh|powershell)(\.exe)?$" (str shell-file))]
    (cond
      (not (string/includes? command " ")) command
      powershell? (str "& \"" command "\"")
      :else (str "\"" command "\""))))

;; Output

(def ^:private most-unacknowledged
  "Characters sent and not yet drawn past which the shell waits, as VS
  Code's terminal waits for its view."
  100000)

(def ^:private resume-below
  "Characters not yet drawn below which a waiting shell carries on."
  5000)

(defn- note!
  "Writes `text` into tab `tab`'s terminal in a dim color, as a word from
  CodeCloud rather than the shell."
  [{:keys [post!]} tab text]
  (post! (protocol/message :host/pty-output {:tab tab :data (str "\r\n\u001b[2m" text "\u001b[22m\r\n")})))

(defn- flush-output!
  "Sends the output gathered for tab `tab` to the view."
  [{:keys [shells post!]} tab]
  (when-let [{:keys [pending]} (get @shells tab)]
    (swap! shells update tab assoc :pending "" :timer nil)
    (when (seq pending)
      (post! (protocol/message :host/pty-output {:tab tab :data pending})))))

(defn- take-output!
  "Gathers output of tab `tab`'s shell for a few milliseconds, as a program
  drawing writes in many small pieces, keeps the latest to show after the
  view reloads, and holds the shell while the view has much to draw."
  [{:keys [shells] :as context} tab data]
  (let [batch-milliseconds 8
        most-batched 65536
        most-replayed 131072]
    (when-let [{:keys [^js pty]} (get @shells tab)]
      (swap! shells update tab
             (fn [shell]
               (let [replay (str (:replay shell) data)]
                 (-> shell
                     (update :pending str data)
                     (assoc :replay (subs replay (max 0 (- (count replay) most-replayed))))
                     (update :unacknowledged + (count data))))))
      (let [{:keys [pending timer unacknowledged paused?]} (get @shells tab)]
        (when (and (> unacknowledged most-unacknowledged) (not paused?))
          (swap! shells assoc-in [tab :paused?] true)
          (.pause pty))
        (cond
          (> (count pending) most-batched) (flush-output! context tab)
          (nil? timer) (swap! shells assoc-in [tab :timer]
                              (js/setTimeout #(flush-output! context tab) batch-milliseconds)))))))

(defn acknowledge!
  "Notes that the view drew `characters` of tab `tab`'s output, letting a
  waiting shell carry on once little is left to draw."
  [{:keys [shells]} {:keys [tab characters]}]
  (when-let [{:keys [^js pty paused?]} (get @shells tab)]
    (swap! shells update-in [tab :unacknowledged] #(max 0 (- % (or characters 0))))
    (when (and paused? (< (get-in @shells [tab :unacknowledged]) resume-below))
      (swap! shells assoc-in [tab :paused?] false)
      (.resume pty))))

;; Agents started in a shell

(defn- note-launch!
  "Tells the view when `command-line` starts an agent, so the cloud
  follows it once it connects."
  [{:keys [post!]} label command-line]
  (when-let [agent-name (launch/launched-agent command-line)]
    (post! (protocol/message :host/agent-launched {:agent agent-name :terminal label :at (js/Date.now)}))))

(defn- start-agent!
  "Types the command that starts Claude Code into tab `tab`'s shell once,
  and tells the view it started."
  [{:keys [shells] :as context} tab]
  (when-let [{:keys [^js pty label file started-agent?]} (get @shells tab)]
    (when-not started-agent?
      (swap! shells assoc-in [tab :started-agent?] true)
      (let [command (agent-command file)]
        (.write pty (str command "\r"))
        (note-launch! context label command)))))

;; Tabs

(defn open!
  "Starts a shell in a pseudoterminal for tab `tab`, in the cloud's
  folder, telling the view it is a terminal; with `start-agent?`, it
  starts Claude Code once the shell shows its prompt."
  [{:keys [shells root-directory post!] :as context} {:keys [tab start-agent?]}]
  (let [^js node-pty (available)
        {:keys [file arguments environment]} (shell-launch)
        label (string/replace (path/basename file) #"(?i)\.exe$" "")
        starting-columns 100
        starting-rows 30
        prompt-pause-milliseconds 150
        prompt-patience-milliseconds 2500]
    (try
      (let [^js pty (.spawn node-pty file (clj->js arguments)
                            #js {:name "xterm-256color"
                                 :cols starting-columns
                                 :rows starting-rows
                                 :cwd root-directory
                                 :env (shell-environment environment)})]
        (swap! shells assoc tab {:pty pty :label label :file file :cwd root-directory
                                 :columns starting-columns :rows starting-rows
                                 :pending "" :replay "" :unacknowledged 0 :typing launch/empty-typing})
        (post! (protocol/message :host/shell-status {:tab tab :status :ready :terminal? true :label label :cwd root-directory}))
        (.onData pty (fn [data]
                       (take-output! context tab data)
                       (when (and start-agent? (not (get-in @shells [tab :prompted?])))
                         (swap! shells assoc-in [tab :prompted?] true)
                         (js/setTimeout #(start-agent! context tab) prompt-pause-milliseconds))))
        (.onExit pty (fn [^js exit]
                       (flush-output! context tab)
                       (swap! shells dissoc tab)
                       (let [message (str "The shell exited" (when-let [code (.-exitCode exit)]
                                                               (when-not (zero? code) (str " with code " code)))
                                          ". Open another shell with +.")]
                         (note! context tab message)
                         (post! (protocol/message :host/shell-status {:tab tab :status :closed :terminal? true :message message})))))
        (when start-agent?
          (js/setTimeout #(start-agent! context tab) prompt-patience-milliseconds)))
      (catch :default error
        (let [message (str "The shell did not start: " (.-message error))]
          (post! (protocol/message :host/shell-status {:tab tab :status :failed :terminal? true :message message}))
          (note! context tab message))))))

(defn write!
  "Types `data`, keys from the view, into tab `tab`'s shell, noting each
  command line Enter ends that starts an agent."
  [{:keys [shells] :as context} {:keys [tab data]}]
  (when-let [{:keys [^js pty typing label]} (get @shells tab)]
    (.write pty data)
    (let [{:keys [lines] :as read} (launch/typed typing data)]
      (swap! shells assoc-in [tab :typing] (:typing read))
      (doseq [line lines]
        (note-launch! context label line)))))

(defn resize!
  "Gives tab `tab`'s shell the columns and rows its terminal now has."
  [{:keys [shells]} {:keys [tab columns rows]}]
  (when-let [{:keys [^js pty]} (get @shells tab)]
    (when (and (pos-int? columns) (pos-int? rows))
      (swap! shells update tab assoc :columns columns :rows rows)
      (try (.resize pty columns rows)
           (catch :default _error nil)))))

(defn interrupt!
  "Presses Ctrl+C in tab `tab`'s shell."
  [context {:keys [tab]}]
  (write! context {:tab tab :data "\u0003"}))

(defn close!
  "Ends tab `tab`'s shell."
  [{:keys [shells]} tab]
  (when-let [{:keys [^js pty timer]} (get @shells tab)]
    (swap! shells dissoc tab)
    (js/clearTimeout timer)
    (try (.kill pty)
         (catch :default _error nil))))

(defn announce!
  "Tells a reloaded view about tab `tab`'s shell again, with the latest of
  its output, and nudges its size so a full-screen program draws itself
  afresh."
  [{:keys [shells post!]} tab]
  (when-let [{:keys [^js pty label cwd replay columns rows]} (get @shells tab)]
    (let [nudge-milliseconds 60]
      (post! (protocol/message :host/shell-status {:tab tab :status :ready :terminal? true :label label :cwd cwd}))
      (post! (protocol/message :host/pty-output {:tab tab :data replay :replay? true}))
      (swap! shells assoc-in [tab :unacknowledged] 0)
      (try (.resize pty (max 2 (dec columns)) rows)
           (js/setTimeout #(try (.resize pty columns rows) (catch :default _error nil)) nudge-milliseconds)
           (catch :default _error nil)))))
