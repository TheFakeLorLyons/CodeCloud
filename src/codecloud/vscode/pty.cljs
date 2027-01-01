(ns codecloud.vscode.pty
  "Shells in pseudoterminals, run with VS Code's own node-pty, so the
  extension ships no native code. Output is batched, held back while the
  view catches up, and its tail kept for reloads."
  (:require [clojure.string :as string]
            [codecloud.agents.launch :as launch]
            [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.terminals :as terminals]
            ["fs" :as fs]
            ["module" :as node-module]
            ["path" :as path]))

;; VS Code's node-pty

(defonce ^:private loaded (atom nil))

(defn- load-node-pty
  "From VS Code's folder, or nil."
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
  "node-pty, or nil when this VS Code keeps it out of reach. Shell tabs
  then use VS Code's terminals."
  []
  (when (nil? @loaded)
    (reset! loaded (or (load-node-pty) false)))
  (or @loaded nil))

;; Starting a shell

(defn- windows? []
  (= "win32" (.-platform js/process)))

(defn- shell-launch
  "As VS Code starts it: the default profile's arguments, or a login shell
  on macOS."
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
  "Without VS Code's own variables."
  [extra]
  (let [internal #"^(ELECTRON_.+|VSCODE_(?!SHELL_LOGIN).+|SNAP|SNAP_.*|GDK_PIXBUF_.+)$"
        ;; The extension host's environment need not be a plain object, so its
        ;; variables are read by name.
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

;; Output

(def ^:private most-unacknowledged
  "Characters sent and not yet drawn, past which the shell waits."
  100000)

(def ^:private resume-below
  "Where a waiting shell goes on."
  5000)

(defn- note!
  "Dim, as CodeCloud's word and not the shell's."
  [{:keys [post!]} tab text]
  (post! (protocol/message :host/pty-output {:tab tab :data (str "\r\n\u001b[2m" text "\u001b[22m\r\n")})))

(defn- flush-output! [{:keys [shells post!]} tab]
  (when-let [{:keys [pending]} (get @shells tab)]
    (swap! shells update tab assoc :pending "" :timer nil)
    (when (seq pending)
      (post! (protocol/message :host/pty-output {:tab tab :data pending})))))

(defn- take-output!
  "Gathers for a few milliseconds, since programs draw in many small writes."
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

(defn acknowledge! [{:keys [shells]} {:keys [tab characters]}]
  (when-let [{:keys [^js pty paused?]} (get @shells tab)]
    (swap! shells update-in [tab :unacknowledged] #(max 0 (- % (or characters 0))))
    (when (and paused? (< (get-in @shells [tab :unacknowledged]) resume-below))
      (swap! shells assoc-in [tab :paused?] false)
      (.resume pty))))

;; Agents started in a shell

(defn folder
  "Where the shell of `tab` is now, and so an agent started in it. Without
  Linux's /proc, where it began."
  [{:keys [shells]} tab]
  (when-let [{:keys [^js pty cwd]} (get @shells tab)]
    (try (fs/readlinkSync (str "/proc/" (.-pid pty) "/cwd"))
         (catch :default _error cwd))))

(defn- program-in-front
  "On Windows always the same, as node-pty doesn't know it there."
  [{:keys [^js pty]}]
  (string/replace (path/basename (str (.-process pty))) #"^-" ""))

(defn- shell-in-front?
  "A shell's startup file can put another shell in its place, so the one an
  agent was started from counts too."
  [{:keys [file started-from] :as shell}]
  (and (not (windows?))
       (contains? #{(path/basename file) started-from} (program-in-front shell))))

(defn- watch-for-end!
  "Tells once the shell is back in front, which a busy computer may take a
  while to leave."
  ([context tab] (watch-for-end! context tab {:looks 0 :left? false}))
  ([{:keys [shells post!] :as context} tab {:keys [looks left?]}]
   (let [look-milliseconds 2000
         most-looks-before-leaving 5]
     (js/setTimeout (fn []
                      (when-let [shell (get @shells tab)]
                        (let [in-front? (shell-in-front? shell)]
                          (if (and in-front? (or left? (>= looks most-looks-before-leaving)))
                            (do (swap! shells assoc-in [tab :agent-runs?] false)
                                (post! (protocol/message :host/agent-ended {:tab tab})))
                            (watch-for-end! context tab {:looks (inc looks) :left? (or left? (not in-front?))})))))
                    look-milliseconds))))

(defn- launched! [{:keys [shells post!] :as context} tab agent-name]
  (let [{:keys [label agent-runs?]} (get @shells tab)]
    (swap! shells assoc-in [tab :agent-runs?] true)
    (post! (protocol/message :host/agent-launched {:agent agent-name :tab tab :terminal label :at (js/Date.now)}))
    (when-not (or agent-runs? (windows?))
      (watch-for-end! context tab))))

(defn- look-for-agent!
  "Notices one started from the shell's history, by Tab, or by an alias,
  which the keys typed don't tell. It takes a moment to come in front."
  [{:keys [shells] :as context} tab]
  (doseq [milliseconds [1000 3000 6000]]
    (js/setTimeout (fn []
                     (when-let [{:keys [agent-runs?] :as shell} (get @shells tab)]
                       (when-let [agent-name (when-not agent-runs? (launch/launched-agent (program-in-front shell)))]
                         (launched! context tab agent-name))))
                   milliseconds)))

(defn- start-agent!
  "Once for each shell."
  [{:keys [shells agent-command!] :as context} tab prompt]
  (when-let [{:keys [file started-agent?]} (get @shells tab)]
    (when-not started-agent?
      (swap! shells assoc-in [tab :started-agent?] true)
      (task/then (agent-command! file prompt)
                 (fn [command]
                   ;; A path with spaces can hide the program from a reader of
                   ;; the line, so the launch is reported by name.
                   (when-let [^js pty (get-in @shells [tab :pty])]
                     (.write pty (str command "\r"))
                     (launched! context tab "Claude Code")))))))

;; Tabs

(defn open!
  "`start-agent?` starts Claude Code once the shell is ready, with `prompt`
  as its first message."
  [{:keys [shells root-directory post!] :as context} {:keys [tab start-agent? prompt]}]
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
                         (js/setTimeout #(start-agent! context tab prompt) prompt-pause-milliseconds))))
        (.onExit pty (fn [^js exit]
                       (flush-output! context tab)
                       (swap! shells dissoc tab)
                       (let [message (str "The shell exited" (when-let [code (.-exitCode exit)]
                                                               (when-not (zero? code) (str " with code " code)))
                                          ". Open another shell with +.")]
                         (note! context tab message)
                         (post! (protocol/message :host/agent-ended {:tab tab}))
                         (post! (protocol/message :host/shell-status {:tab tab :status :closed :terminal? true :message message})))))
        (when start-agent?
          (js/setTimeout #(start-agent! context tab prompt) prompt-patience-milliseconds)))
      (catch :default error
        (let [message (str "The shell did not start: " (.-message error))]
          (post! (protocol/message :host/shell-status {:tab tab :status :failed :terminal? true :message message}))
          (note! context tab message))))))

(defn write!
  "Notes when a line typed to the shell, and not to an agent in it, starts
  an agent."
  [{:keys [shells] :as context} {:keys [tab data]}]
  (when-let [{:keys [^js pty typing agent-runs?] :as shell} (get @shells tab)]
    (let [{:keys [lines] :as read} (launch/typed typing data)
          agent-name (some launch/launched-agent lines)
          program (when (string/includes? data "\r") (program-in-front shell))
          to-shell? (and program
                         ;; One not noticed yet may be in front.
                         (not (launch/launched-agent program))
                         (or (windows?) (not agent-runs?) (shell-in-front? shell)))]
      (swap! shells update tab merge {:typing (:typing read)} (when to-shell? {:started-from program}))
      (.write pty data)
      (cond
        (and to-shell? agent-name) (launched! context tab agent-name)
        (and to-shell? (not (windows?))) (look-for-agent! context tab)))))

(defn resize! [{:keys [shells]} {:keys [tab columns rows]}]
  (when-let [{:keys [^js pty]} (get @shells tab)]
    (when (and (pos-int? columns) (pos-int? rows))
      (swap! shells update tab assoc :columns columns :rows rows)
      (try (.resize pty columns rows)
           (catch :default _error nil)))))

(defn interrupt! [context {:keys [tab]}]
  (write! context {:tab tab :data "\u0003"}))

(defn close! [{:keys [shells]} tab]
  (when-let [{:keys [^js pty timer]} (get @shells tab)]
    (swap! shells dissoc tab)
    (js/clearTimeout timer)
    (try (.kill pty)
         (catch :default _error nil))))

(defn announce!
  "For a reloaded view. A nudge to the size makes full-screen programs draw again."
  [{:keys [shells post!]} tab]
  (when-let [{:keys [^js pty label cwd replay columns rows]} (get @shells tab)]
    (let [nudge-milliseconds 60]
      (post! (protocol/message :host/shell-status {:tab tab :status :ready :terminal? true :label label :cwd cwd}))
      (post! (protocol/message :host/pty-output {:tab tab :data replay :replay? true}))
      (swap! shells assoc-in [tab :unacknowledged] 0)
      (try (.resize pty (max 2 (dec columns)) rows)
           (js/setTimeout #(try (.resize pty columns rows) (catch :default _error nil)) nudge-milliseconds)
           (catch :default _error nil)))))
