(ns codecloud.vscode.agents
  "The agent hub inside VS Code: its token, port, settings, status bar
  item, and how agents are connected to it."
  (:require ["child_process" :as child-process]
            [clojure.string :as string]
            [codecloud.agents.hub :as hub]
            [codecloud.agents.launch :as launch]
            [codecloud.agents.roster :as roster]
            [codecloud.io.files :as files]
            [codecloud.io.mcp-http :as mcp-http]
            [codecloud.io.task :as task]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.api.secret-store :as secret-store]
            [codecloud.vscode.api.terminals :as terminals]
            [codecloud.vscode.settings :as settings]
            [codecloud.vscode.tours :as tours]
            ["crypto" :as crypto]
            ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]))

(declare connect-agent! connect-running!)

(def ^:private token-key "codecloud.agentToken")

(def ^:private port-memory-key "codecloud.agentPort")

(def ^:private server-name
  "As in Claude Code's mcp__codecloud__ tools."
  "codecloud")

(def ^:private provider-id
  "As package.json contributes it."
  "codecloud.hub")

(def ^:private hub-config-name
  "Holds the token, so it is private and goes when the hub stops."
  "claude-code-hub.json")

(defn create []
  (atom {:status :stopped :hub nil :token nil :present [] :problem nil :status-item nil :offer nil}))

;; What the cloud and the status bar show

(defn- summary [{:keys [status hub present problem]}]
  {:serving? (= :serving status)
   :url (when (and hub (= :serving status)) (hub/url hub))
   :agents (mapv #(select-keys % [:name :since :status]) present)
   :reporting (settings/agents-reporting)
   :wavescope-bands (settings/agents-wavescope-bands)
   :listen-on-tours? (settings/listen-on-tours?)
   :problem problem})

(defn- clock-time [milliseconds]
  (.toLocaleTimeString (js/Date. milliseconds) js/undefined #js {:hour "numeric" :minute "2-digit"}))

(defn- status-tooltip [{:keys [hub present]}]
  (string/join "\n" (concat [(str "CodeCloud's agent hub at " (hub/url hub))]
                            (if (seq present)
                              (map (fn [{agent-name :name :keys [status since]}]
                                     (if (= :reconnecting status)
                                       (str agent-name ", reconnecting")
                                       (str agent-name ", here since " (clock-time since))))
                                   present)
                              ["No agent is connected."])
                            ["Click to connect an agent."])))

(defn- show-status! [{:keys [agents agent-summary]}]
  (let [{:keys [status present problem status-item] :as current} @agents]
    (when status-item
      (case status
        :serving (prompts/show-status! status-item {:text (let [connected (roster/connected-count present)]
                                                            (if (pos? connected) (str "$(radio-tower) " connected) "$(radio-tower)"))
                                                    :tooltip (status-tooltip current)
                                                    :command "codecloud.connectAgent"})
        :failed (prompts/show-status! status-item {:text "$(radio-tower) $(warning)"
                                                   :tooltip (str "CodeCloud's agent hub did not start: " problem)
                                                   :command "codecloud.connectAgent"})
        (prompts/hide-status! status-item)))
    (reset! agent-summary (summary current))))

(defn- agents-changed! [host present]
  (when (not= present (:present @(:agents host)))
    (swap! (:agents host) assoc :present present)
    (show-status! host)))

(def ^:private no-presence {:agents [] :pins []})

(defn agents-present? [{:keys [agents]}]
  (boolean (seq (:present @agents))))

(defn note-change!
  "See codecloud.agents.hub/note-change!."
  [{:keys [agents]} change]
  (when-let [running (:hub @agents)]
    (hub/note-change! running change)))

(defn dismiss-pin! [{:keys [agents]} pin-id]
  (when-let [running (:hub @agents)]
    (hub/dismiss-pin! running pin-id)))

;; The token and the port

(defn- fresh-token []
  (let [token-bytes 32]
    (.toString (.randomBytes crypto token-bytes) "hex")))

(defn- token!
  "Made and stored the first time. Without a keychain it lasts until VS
  Code closes."
  [{:keys [secrets log!]}]
  (-> (task/resolved nil)
      (task/then (fn [_] (secret-store/secret secrets token-key)))
      (task/then (fn [stored]
                   (or stored
                       (let [made (fresh-token)]
                         (task/then (secret-store/store-secret! secrets token-key made) (fn [_] made))))))
      (task/recover (fn [error]
                      (log! (str "VS Code could not keep the agent token in its secret storage ("
                                 (task/error-text error) "), so the token lasts until VS Code closes."))
                      (fresh-token)))))

(defn- wanted-port
  "The setting's, else the one this workspace had before, else 0 for any."
  [{:keys [workspace-state]}]
  (let [configured (settings/agents-port)]
    (if (pos? configured)
      configured
      (or (configuration/remembered workspace-state port-memory-key) 0))))

(defn- wavescope-command
  "Electron runs as Node when ELECTRON_RUN_AS_NODE is set."
  [{:keys [extension-uri]}]
  {:command (.-execPath js/process)
   :arguments [(path/join (api/uri-path extension-uri) "dist" "wavescope.mjs")]
   :environment {"ELECTRON_RUN_AS_NODE" "1"}})

(defn- hub-options [{:keys [cloud-context carets presence-summary] :as host} token port]
  {:address (settings/agents-address)
   :port port
   :token token
   :version (:version host)
   :roots folders/workspace-folder-paths
   :wavescope (wavescope-command host)
   :cloud #(cloud-context host)
   :carets (fn [] @carets)
   :reporting settings/agents-reporting
   :wavescope-bands settings/agents-wavescope-bands
   :listen-on-tours? settings/listen-on-tours?
   :show-tests? settings/show-tests?
   :on-agents #(agents-changed! host %)
   :on-presence #(reset! presence-summary %)
   :log! (:log! host)})

(defn- note-moved-port!
  "Agents know the old port, so the person can choose to keep the new one."
  [{:keys [workspace-state] :as host} wanted running]
  (let [keep-label (str "Keep port " (:port running))]
    (task/then (prompts/warning-message (str "Port " wanted ", where this workspace's agents reach CodeCloud, is in use, "
                                             "so the agent hub runs at port " (:port running) " for now.")
                                        keep-label "Connect an Agent")
               (fn [choice]
                 (cond
                   (= keep-label choice) (configuration/remember! workspace-state port-memory-key (:port running))
                   (= "Connect an Agent" choice) (connect-agent! host))))))

(defn- listen!
  "Takes another port when the workspace's old one is in use, but never
  when the setting names one."
  [{:keys [workspace-state] :as host} token]
  (let [wanted (wanted-port host)
        configured? (pos? (settings/agents-port))]
    (-> (hub/start! (hub-options host token wanted))
        (task/then (fn [running]
                     (when (and (zero? wanted) (not configured?))
                       (configuration/remember! workspace-state port-memory-key (:port running)))
                     running))
        (task/recover (fn [error]
                        (if (and (= "EADDRINUSE" (.-code error)) (pos? wanted) (not configured?))
                          (task/then (hub/start! (hub-options host token 0))
                                     (fn [running]
                                       (note-moved-port! host wanted running)
                                       running))
                          (task/rejected error)))))))

;; The person's caret

(defn record-caret!
  "For agents that ask. `caret` is {:file :line :column :anchor-line
  :anchor-column :source :at}, zero-based."
  [{:keys [carets]} caret]
  (let [most-files 64
        placed (update caret :file path/normalize)
        file (:file placed)]
    (swap! carets (fn [{:keys [by-file]}]
                    (let [kept (if (and (>= (count by-file) most-files) (not (contains? by-file file)))
                                 (dissoc by-file (key (apply min-key (comp :at val) by-file)))
                                 by-file)]
                      {:latest placed :by-file (assoc kept file placed)})))))

(defn watch-carets! [host]
  (let [record! (fn [{file-path :path :as moved}]
                  (record-caret! host (-> moved
                                          (select-keys [:line :column :anchor-line :anchor-column])
                                          (assoc :file file-path :source :editor :at (js/Date.now)))))]
    (when-let [current (editors/active-editor-selection)]
      (record! current))
    (editors/on-selection-change! record!)))

;; Starting and stopping

(defn- offer-description
  "For VS Code's own agents. nil while not serving."
  [{:keys [agents version]}]
  (let [{:keys [status hub token]} @agents]
    (when (= :serving status)
      {:label "CodeCloud"
       :url (hub/url hub)
       :headers {"Authorization" (str "Bearer " token)}
       :version version})))

(defn- told-vscode! [{:keys [agents]}]
  (when-let [changed! (:changed! (:offer @agents))]
    (changed!)))

(defn- start-now! [{:keys [agents log!] :as host}]
  (if-not (settings/agents-enabled?)
    (do (swap! agents assoc :status :stopped :problem nil :present [])
        (show-status! host)
        (task/resolved nil))
    (do (swap! agents assoc :status :starting :problem nil)
        (-> (token! host)
            (task/then (fn [token]
                         (swap! agents assoc :token token)
                         (listen! host token)))
            (task/then (fn [running]
                         (swap! agents assoc :status :serving :hub running :present [])
                         (log! (str "The agent hub serves MCP at " (hub/url running)
                                    (when-not (mcp-http/loopback-host? (:address running))
                                      (str ", listening on " (:address running) " for other computers"))
                                    "."))
                         (show-status! host)
                         (told-vscode! host)
                         running))
            (task/recover (fn [error]
                            (swap! agents assoc :status :failed :hub nil :problem (task/error-text error))
                            (log! (str "The agent hub did not start: " (task/error-text error)))
                            (show-status! host)
                            nil))))))

(defn- remove-hub-config! [{:keys [storage-directory]}]
  (when storage-directory
    (-> (.rm (.-promises fs) (path/join storage-directory hub-config-name) #js {:force true})
        (task/recover (fn [_error] nil)))))

(defn- stop-now! [{:keys [agents presence-summary] :as host}]
  (let [running (:hub @agents)]
    (swap! agents assoc :status :stopped :hub nil :present [])
    (reset! presence-summary no-presence)
    (show-status! host)
    (told-vscode! host)
    (remove-hub-config! host)
    (if running (hub/stop! running) (task/resolved nil))))

(defn- in-turn!
  "Waits for earlier starts and stops, so quick changes to the settings
  never leave two hubs running."
  [{:keys [agents]} step]
  (let [turn (-> (or (:turn @agents) (task/resolved nil))
                 (task/recover (fn [_error] nil))
                 (task/then (fn [_] (step))))]
    (swap! agents assoc :turn turn)
    turn))

(defn- start! [host]
  (in-turn! host #(start-now! host)))

(defn stop! [host]
  (in-turn! host #(stop-now! host)))

(defn- restart! [host]
  (in-turn! host #(task/then (stop-now! host) (fn [_] (start-now! host)))))

(defn activate! [{:keys [agents] :as host}]
  (let [status-priority 90 ; among items on the right, a higher priority sits further left
        status-item (prompts/status-bar-item "codecloud.agents" "CodeCloud agents" status-priority)
        offer (api/offer-mcp-server! provider-id #(offer-description host))]
    (swap! agents assoc :status-item status-item :offer offer)
    (start! host)
    (cond-> [status-item
             (configuration/on-settings-change! (fn [affects?]
                                                  (cond
                                                    (some affects? ["codecloud.agents.enabled" "codecloud.agents.address" "codecloud.agents.port"])
                                                    (restart! host)

                                                    ;; Agents stay connected and list their tools
                                                    ;; again.
                                                    (some affects? ["codecloud.agents.reporting" "codecloud.agents.wavescopeBands"])
                                                    (do (some-> (:hub @agents) hub/tools-changed!)
                                                        (show-status! host))

                                                    (affects? "codecloud.agents.listenOnTours")
                                                    (show-status! host))))]
      offer (conj (:disposable offer)))))

;; Connecting agents

(defn- claude-code? [running]
  (= "Claude Code" (:agent running)))

(defn- copy! [text what-was-copied]
  (task/then (prompts/write-clipboard! text)
             (fn [_] (prompts/info-message what-was-copied))))

(defn- claude-code-lines
  "Local scope keeps the token out of the repository."
  [url token]
  [(str "claude mcp remove " server-name " --scope local")
   (str "claude mcp add --transport http --scope local " server-name " " url
        " --header \"Authorization: Bearer " token "\"")])

(defn- pretty-json [data]
  (js/JSON.stringify (clj->js data) nil 2))

(defn claude-code-command!
  "Writes the hub's file each time, since the token may have been replaced.
  `prompt` is its first message, or nil."
  [{:keys [agents storage-directory log!]} shell-file prompt]
  (let [{:keys [status hub token]} @agents
        command-with (fn [hub-config-file]
                       (launch/agent-command {:claude-command (settings/agents-claude-command)
                                              :shell-file shell-file
                                              :hub-config-file hub-config-file
                                              :prompt prompt}))]
    (if (and (= :serving status) storage-directory)
      (let [hub-config-file (path/join storage-directory hub-config-name)]
        (-> (files/write-private-text hub-config-file (pretty-json (launch/hub-config server-name (hub/url hub) token)))
            (task/then (fn [_] (command-with hub-config-file)))
            (task/recover (fn [error]
                            (log! (str "CodeCloud could not write the hub's address for Claude Code (" (task/error-text error)
                                       "), so Claude Code starts without it."))
                            (command-with nil)))))
      (task/resolved (command-with nil)))))

(defn- opencode-entry [url token]
  (pretty-json {"$schema" "https://opencode.ai/config.json"
                "mcp" {server-name {"type" "remote"
                                    "url" url
                                    "enabled" true
                                    "headers" {"Authorization" (str "Bearer " token)}}}}))

(defn- codex-table [url token]
  (str "[mcp_servers." server-name "]\n"
       "url = \"" url "\"\n"
       "http_headers = { \"Authorization\" = \"Bearer " token "\" }\n"))

(defn- generic-configuration [url token]
  (pretty-json {"mcpServers" {server-name {"type" "http"
                                           "url" url
                                           "headers" {"Authorization" (str "Bearer " token)}}}}))

(defn- other-computer-urls
  "For agents in virtual machines, when the hub listens beyond this computer."
  [running]
  (when-not (mcp-http/loopback-host? (:address running))
    (for [[_interface-name addresses] (js->clj (.networkInterfaces os) :keywordize-keys true)
          {:keys [family address internal]} addresses
          :when (and (not internal) (or (= "IPv4" family) (= 4 family)))]
      (str "http://" address ":" (:port running) hub/endpoint))))

(defn- serving-choices [{:keys [agents] :as host} {:keys [prompt running]}]
  (let [{:keys [hub token]} @agents
        url (hub/url hub)
        by-files (or prompt (str "I look at this codebase in CodeCloud. The file " (tours/guide-file host)
                                 " says how you give me a tour of it there, and answer what I type on one."))]
    (concat
     (when (claude-code? running)
       [{:label "$(plug) Claude Code, running in a shell tab" :description "Connect it, and go on with your conversation"
         :value [:connect-running]}])
     [{:label "$(plug) Claude Code" :description "Register the hub with Claude Code for this folder, also for one that is running"
       :value [:register-claude-code]}
      {:label "$(terminal) Claude Code here" :description "Start Claude Code in a shell tab of the cloud"
       :value [:start-claude-code]}
      {:label "$(copy) Any agent that is running" :description "Copy what to tell it, to give tours by their files"
       :value [:copy by-files "Copied what to tell an agent. Paste it to one that works in this folder."]}
      {:separator "By its settings"}
      {:label "$(copy) Claude Code" :description "Copy the claude mcp add command"
       :value [:copy (last (claude-code-lines url token))
               "Copied the command that connects Claude Code. Run it in the workspace folder."]}
      {:label "$(copy) opencode" :description "Copy an entry for opencode.json"
       :value [:copy (opencode-entry url token)
               "Copied an MCP entry for opencode. Merge it into ~/.config/opencode/opencode.json, outside the repository, since it holds the token."]}
      {:label "$(copy) Codex" :description "Copy a table for ~/.codex/config.toml"
       :value [:copy (codex-table url token) "Copied a table for Codex. Add it to ~/.codex/config.toml."]}
      {:label "$(vscode) VS Code's agents"
       :description (if (api/mcp-servers-supported?) "Offered to them already" "Need VS Code 1.101 or later")
       :value [:vscode]}
      {:separator "Any MCP client"}
      {:label "$(copy) Copy the URL" :description url :value [:copy url "Copied the hub's URL."]}
      {:label "$(copy) Copy the token" :description "Sent as Authorization: Bearer"
       :value [:copy token "Copied the hub's token."]}
      {:label "$(copy) Copy a JSON configuration" :description "The mcpServers form many clients read"
       :value [:copy (generic-configuration url token) "Copied a JSON configuration for the hub."]}]
     (for [remote-url (other-computer-urls hub)]
       {:label "$(copy) Copy the URL for another computer" :description remote-url
        :value [:copy remote-url "Copied the hub's URL on this computer's network."]})
     [{:separator "Hub"}
      {:label "$(key) Replace the token" :description "Agents connected now must connect again" :value [:replace-token]}
      {:label "$(output) Show the hub's log" :value [:log]}
      {:label "$(settings-gear) Settings" :value [:settings]}])))

(defn- stopped-choices [{:keys [status problem]}]
  (concat (if (= :failed status)
            [{:label "$(refresh) Try again" :description problem :value [:restart]}
             {:label "$(output) Show the hub's log" :value [:log]}]
            [{:label "$(radio-tower) Turn the agent hub on" :value [:enable]}])
          [{:label "$(settings-gear) Settings" :value [:settings]}]))

(defn- connect-placeholder [{:keys [status present problem]}]
  (case status
    :serving (let [connected (filter #(= :connected (:status %)) present)]
               (if (seq connected)
                 (str (count connected) (if (= 1 (count connected)) " agent" " agents") " connected: "
                      (string/join ", " (map :name connected)))
                 "No agent is connected yet"))
    :failed (str "The agent hub did not start: " problem)
    :starting "The agent hub is starting"
    "The agent hub is off"))

(defn- replace-token! [{:keys [agents secrets log!] :as host}]
  (task/then (prompts/confirm "Replace the agent hub's token?"
                              "Every agent connected now is refused until connected again with the new token."
                              "Replace")
             (fn [confirmed?]
               (when confirmed?
                 (let [token (fresh-token)]
                   (-> (secret-store/store-secret! secrets token-key token)
                       (task/recover (fn [error]
                                       (log! (str "VS Code could not store the new token (" (task/error-text error)
                                                  "), so it lasts until VS Code closes."))))
                       (task/then (fn [_]
                                    (swap! agents assoc :token token)
                                    (when-let [running (:hub @agents)]
                                      (hub/set-token! running token))
                                    (told-vscode! host)
                                    (task/then (prompts/info-message "Replaced the token. Connect agents again with the new one."
                                                                     "Connect an Agent")
                                               (fn [choice]
                                                 (when choice (connect-agent! host))))))))))))

(defn- quoted-for-cmd [argument]
  (if (re-find #"[\s\"&|<>^%]" argument)
    (str "\"" (string/replace argument "\"" "\\\"") "\"")
    argument))

(defn- run-claude!
  "In `folder`. Resolves to {:exit :out :err}, :exit nil when it could not
  start."
  [folder arguments]
  (js/Promise.
   (fn [fulfill _reject]
     (let [command (settings/agents-claude-command)
           most-milliseconds 30000
           options #js {:cwd folder :timeout most-milliseconds :windowsHide true}
           finish (fn [^js error stdout stderr]
                    (fulfill {:exit (cond
                                      (nil? error) 0
                                      (number? (.-code error)) (.-code error))
                              :out (str stdout)
                              :err (str stderr)}))]
       (if (= "win32" (.-platform js/process))
         (child-process/exec (string/join " " (map quoted-for-cmd (cons command arguments))) options finish)
         (child-process/execFile command (clj->js arguments) options finish))))))

(defn- start-claude-code! [prompt]
  (api/execute-command "codecloud.startClaudeCode" prompt))

(defn- register-claude-code!
  "For `folder` alone, since Claude Code keeps it so. Replaces a stale
  registration. Offers the command to run by hand when Claude Code can't be
  run. `then!` is called once Claude Code reaches the hub from there."
  [{:keys [agents]} folder then!]
  (let [{:keys [hub token]} @agents
        url (hub/url hub)
        command (settings/agents-claude-command)
        failed! (fn [{:keys [exit err]}]
                  (let [terminal-label "Run It in a Terminal"
                        copy-label "Copy the Command"]
                    (task/then (prompts/warning-message (if (nil? exit)
                                                          (str "CodeCloud could not run " command ", Claude Code's command. "
                                                               "Install Claude Code, or name its command in the setting "
                                                               "codecloud.agents.claudeCommand.")
                                                          (str "Claude Code did not register the hub: "
                                                               (or (first (remove string/blank? (string/split-lines err))) "it gave no reason.")))
                                                        terminal-label copy-label)
                               (fn [choice]
                                 (cond
                                   (= terminal-label choice) (terminals/run-in-terminal! "Claude Code" folder
                                                                                         (claude-code-lines url token))
                                   (= copy-label choice) (copy! (last (claude-code-lines url token))
                                                                "Copied the command that connects Claude Code. Run it in the workspace folder."))))))]
    (prompts/status-message-while!
     "$(sync~spin) Registering CodeCloud's hub with Claude Code"
     (-> (run-claude! folder ["mcp" "get" server-name])
             (task/then (fn [{:keys [exit out] :as found}]
                          (cond
                            (nil? exit) found
                            (and (zero? exit) (string/includes? out url) (string/includes? out token)) :registered
                            :else (-> (run-claude! folder ["mcp" "remove" server-name "--scope" "local"])
                                      (task/then (fn [_]
                                                   (run-claude! folder ["mcp" "add" "--transport" "http" "--scope" "local" server-name url
                                                                 "--header" (str "Authorization: Bearer " token)])))
                                      (task/then (fn [{:keys [exit] :as added}] (if (= 0 exit) :added added)))))))
             (task/then (fn [outcome]
                          (if (contains? #{:registered :added} outcome)
                            (then!)
                            (failed! outcome))))))))

(def ^:private take-up-command
  "Has a running Claude Code read its MCP servers again."
  "/reload-plugins")

(defn- tell-registered! [prompt folder]
  (let [copy-label (str "Copy " take-up-command)
        start-label "Start Claude Code Here"]
    (task/then (prompts/info-message (str "Claude Code reaches CodeCloud's hub from " (path/basename folder) " now. One that is running there connects "
                                          "once you type " take-up-command " in it, and one you start there connects by itself.")
                                     copy-label start-label)
               (fn [choice]
                 (condp = choice
                   copy-label (copy! take-up-command (str "Copied " take-up-command ". Send it in Claude Code."))
                   start-label (start-claude-code! prompt)
                   nil)))))

(defn- act! [{:keys [channel] :as host} {:keys [prompt] :as request} [action & details]]
  (case action
    :connect-running (connect-running! host request)
    :register-claude-code (let [folder (or (first (folders/workspace-folder-paths)) "")]
                            (register-claude-code! host folder #(tell-registered! prompt folder)))
    :start-claude-code (start-claude-code! prompt)
    :copy (let [[text what-was-copied] details]
            (copy! text what-was-copied))
    :vscode (prompts/info-message (if (api/mcp-servers-supported?)
                                    (str "VS Code's agents list CodeCloud among their MCP servers. "
                                         "Start it from MCP: List Servers if it is not running.")
                                    (str "This VS Code is older than 1.101, the first that lets extensions offer MCP servers. "
                                         "Add the hub by hand with Copy a JSON configuration.")))
    :replace-token (replace-token! host)
    :log (prompts/show-channel! channel)
    :settings (api/execute-command "workbench.action.openSettings" "codecloud.agents")
    :restart (restart! host)
    :enable (configuration/update-setting! "codecloud" "agents.enabled" true)
    nil))

(defn connect-agent!
  "`prompt` is what Claude Code is asked first, when it is started from
  here. `running` is an agent in a shell tab that isn't connected, as
  `connect-running!` takes it."
  ([host] (connect-agent! host {}))
  ([{:keys [agents] :as host} request]
   (let [current @agents]
     (task/then (prompts/choose "Connect an agent to CodeCloud"
                                (connect-placeholder current)
                                (if (= :serving (:status current)) (serving-choices host request) (stopped-choices current)))
                (fn [choice]
                  (when choice (act! host request choice)))))))

(defn connect-running!
  "`running` is {:agent :folder}, the folder it runs in, and `hub-command!`
  takes what the person is to send to it. Other agents than Claude Code take
  up the hub only from their settings, so the menu tells what goes there."
  [{:keys [agents] :as host} {:keys [running hub-command!] :as request}]
  (if (and (claude-code? running) (= :serving (:status @agents)))
    (register-claude-code! host (:folder running) #(hub-command! take-up-command))
    (connect-agent! host (dissoc request :running))))
