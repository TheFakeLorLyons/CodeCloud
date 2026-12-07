(ns codecloud.vscode.agents
  "The agent hub inside VS Code: its token in secret storage, its port per
  workspace, its settings and status bar item, and the command registering
  it with MCP clients, Claude Code included."
  (:require ["child_process" :as child-process]
            [clojure.string :as string]
            [codecloud.agents.hub :as hub]
            [codecloud.agents.roster :as roster]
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
            ["crypto" :as crypto]
            ["os" :as os]
            ["path" :as path]))

(declare connect-agent!)

(def ^:private token-key "codecloud.agentToken")

(def ^:private port-memory-key "codecloud.agentPort")

(def ^:private server-name
  "The name agents know the hub by, as in Claude Code's mcp__codecloud__ tools."
  "codecloud")

(def ^:private provider-id
  "The MCP server definition provider package.json contributes."
  "codecloud.hub")

(defn create
  "The agents' part of the host's state, before the hub starts."
  []
  (atom {:status :stopped :hub nil :token nil :present [] :problem nil :status-item nil :offer nil}))

;; What the cloud and the status bar show

(defn- summary
  "What a cloud's view needs to show the hub, whether it serves, where,
  the agents present, and what went wrong when it could not start."
  [{:keys [status hub present problem]}]
  {:serving? (= :serving status)
   :url (when (and hub (= :serving status)) (hub/url hub))
   :agents (mapv #(select-keys % [:name :since :status]) present)
   :reporting (settings/agents-reporting)
   :wavescope-bands (settings/agents-wavescope-bands)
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

(defn- show-status!
  "Brings the status bar item and every cloud's view up to date."
  [{:keys [agents agent-summary]}]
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

(def ^:private no-presence
  "Where agents work while no hub serves."
  {:agents [] :pins []})

(defn agents-present?
  "True while an agent is connected to the hub."
  [{:keys [agents]}]
  (boolean (seq (:present @agents))))

(defn note-change!
  "Tells the hub of a change no person made, as
  codecloud.agents.hub/note-change! takes it."
  [{:keys [agents]} change]
  (when-let [running (:hub @agents)]
    (hub/note-change! running change)))

(defn dismiss-pin!
  "Takes away pin `pin-id`, which the person dismissed in a cloud."
  [{:keys [agents]} pin-id]
  (when-let [running (:hub @agents)]
    (hub/dismiss-pin! running pin-id)))

;; The token and the port

(defn- fresh-token []
  (let [token-bytes 32]
    (.toString (.randomBytes crypto token-bytes) "hex")))

(defn- token!
  "Resolves to the hub's token, made and stored the first time. Without a
  reachable keychain the token lasts until VS Code closes."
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
  "The port to ask for, the one the setting names, else the one this
  workspace's hub had before, else 0 for any free port."
  [{:keys [workspace-state]}]
  (let [configured (settings/agents-port)]
    (if (pos? configured)
      configured
      (or (configuration/remembered workspace-state port-memory-key) 0))))

(defn- wavescope-command
  "How to run the bundled wavescope, with VS Code's own Node, which the
  Electron program running the extension host becomes when
  ELECTRON_RUN_AS_NODE is set."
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
   :on-agents #(agents-changed! host %)
   :on-presence #(reset! presence-summary %)
   :log! (:log! host)})

(defn- note-moved-port!
  "Tells the person the hub could not have the port this workspace's
  agents know and offers to keep the new one."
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
  "Starts the hub at the wanted port. When another program holds a port
  this workspace's hub had before, the hub takes any free port for now;
  a port the setting names is never swapped for another."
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
  "Remembers `caret`, {:file :line :column :anchor-line :anchor-column
  :source :at} with positions counted from zero, as where the person's
  caret is now and where it was last in its file, for agents asking."
  [{:keys [carets]} caret]
  (let [most-files 64
        placed (update caret :file path/normalize)
        file (:file placed)]
    (swap! carets (fn [{:keys [by-file]}]
                    (let [kept (if (and (>= (count by-file) most-files) (not (contains? by-file file)))
                                 (dissoc by-file (key (apply min-key (comp :at val) by-file)))
                                 by-file)]
                      {:latest placed :by-file (assoc kept file placed)})))))

(defn watch-carets!
  "Follows the caret in VS Code's editors, starting from the active
  editor's. Returns the disposable that stops following."
  [host]
  (let [record! (fn [{file-path :path :as moved}]
                  (record-caret! host (-> moved
                                          (select-keys [:line :column :anchor-line :anchor-column])
                                          (assoc :file file-path :source :editor :at (js/Date.now)))))]
    (when-let [current (editors/active-editor-selection)]
      (record! current))
    (editors/on-selection-change! record!)))

;; Starting and stopping

(defn- offer-description
  "The hub as VS Code's agents see it, or nil while it is not serving."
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

(defn- start-now!
  "Starts the hub when the settings allow it, reporting the outcome in
  the status bar and the log."
  [{:keys [agents log!] :as host}]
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
                                    (when-not (mcp-http/loopback-address? (:address running))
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

(defn- stop-now!
  "Stops the hub, resolving once it closed."
  [{:keys [agents presence-summary] :as host}]
  (let [running (:hub @agents)]
    (swap! agents assoc :status :stopped :hub nil :present [])
    (reset! presence-summary no-presence)
    (show-status! host)
    (told-vscode! host)
    (if running (hub/stop! running) (task/resolved nil))))

(defn- in-turn!
  "Runs `step` once every start and stop asked for earlier has finished,
  so settings changed in quick succession never leave two hubs running."
  [{:keys [agents]} step]
  (let [turn (-> (or (:turn @agents) (task/resolved nil))
                 (task/recover (fn [_error] nil))
                 (task/then (fn [_] (step))))]
    (swap! agents assoc :turn turn)
    turn))

(defn start!
  "Starts the hub, in turn with other starts and stops."
  [host]
  (in-turn! host #(start-now! host)))

(defn stop!
  "Stops the hub, in turn with other starts and stops, resolving once it
  closed."
  [host]
  (in-turn! host #(stop-now! host)))

(defn restart!
  "Stops the hub and starts it again with the current settings."
  [host]
  (in-turn! host #(task/then (stop-now! host) (fn [_] (start-now! host)))))

(defn activate!
  "Creates the status bar item, offers the hub to VS Code's agents, starts
  the hub, and restarts it whenever its settings change. Returns the
  disposables to keep with the extension."
  [{:keys [agents] :as host}]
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

                                                    ;; Agents keep their connections and list their tools again.
                                                    (some affects? ["codecloud.agents.reporting" "codecloud.agents.wavescopeBands"])
                                                    (do (some-> (:hub @agents) hub/tools-changed!)
                                                        (show-status! host)))))]
      offer (conj (:disposable offer)))))

;; Connecting agents

(defn- copy! [text what-was-copied]
  (task/then (prompts/write-clipboard! text)
             (fn [_] (prompts/info-message what-was-copied))))

(defn- claude-code-lines
  "Commands that give Claude Code the hub at its local scope, which keeps
  the token in Claude Code's own configuration outside the repository,
  after removing an earlier entry of the same name."
  [url token]
  [(str "claude mcp remove " server-name " --scope local")
   (str "claude mcp add --transport http --scope local " server-name " " url
        " --header \"Authorization: Bearer " token "\"")])

(defn- pretty-json [data]
  (js/JSON.stringify (clj->js data) nil 2))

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
  "The hub's URL at each of this computer's IPv4 addresses on a network,
  for agents in virtual machines or on other computers, when the hub
  listens beyond this computer."
  [running]
  (when-not (mcp-http/loopback-address? (:address running))
    (for [[_interface-name addresses] (js->clj (.networkInterfaces os) :keywordize-keys true)
          {:keys [family address internal]} addresses
          :when (and (not internal) (or (= "IPv4" family) (= 4 family)))]
      (str "http://" address ":" (:port running) hub/endpoint))))

(defn- serving-choices [{:keys [hub token]}]
  (let [url (hub/url hub)]
    (concat
     [{:label "$(plug) Claude Code" :description "Register the hub with Claude Code for this folder"
       :value [:register-claude-code]}
      {:label "$(terminal) Claude Code here" :description "Start Claude Code in a shell tab of the cloud"
       :value [:start-claude-code]}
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

(defn- quoted-for-cmd
  "`argument` as Windows' command interpreter reads it whole, quoted when
  it holds a space or a character the interpreter treats specially."
  [argument]
  (if (re-find #"[\s\"&|<>^%]" argument)
    (str "\"" (string/replace argument "\"" "\\\"") "\"")
    argument))

(defn- run-claude!
  "Runs Claude Code's command line with `arguments` in the first workspace
  folder, out of sight, resolving to {:exit :out :err}, :exit nil when it
  could not start. On Windows the command interpreter runs it."
  [arguments]
  (js/Promise.
   (fn [fulfill _reject]
     (let [command (settings/agents-claude-command)
           most-milliseconds 30000
           options #js {:cwd (first (folders/workspace-folder-paths)) :timeout most-milliseconds :windowsHide true}
           finish (fn [^js error stdout stderr]
                    (fulfill {:exit (cond
                                      (nil? error) 0
                                      (number? (.-code error)) (.-code error)
                                      :else nil)
                              :out (str stdout)
                              :err (str stderr)}))]
       (if (= "win32" (.-platform js/process))
         (child-process/exec (string/join " " (map quoted-for-cmd (cons command arguments))) options finish)
         (child-process/execFile command (clj->js arguments) options finish))))))

(defn- start-claude-code! []
  (api/execute-command "codecloud.startClaudeCode"))

(defn- offer-start!
  "Shows `text` with a button that starts Claude Code in a shell tab of
  the cloud."
  [text]
  (let [start-label "Start Claude Code Here"]
    (task/then (prompts/info-message text start-label)
               (fn [choice] (when (= start-label choice) (start-claude-code!))))))

(defn- register-claude-code!
  "Registers the hub with Claude Code at local scope, keeping the token
  outside the repository. A matching registration stays and a stale one is
  replaced; when Claude Code cannot run, offers the command to run by hand."
  [{:keys [agents]}]
  (let [{:keys [hub token]} @agents
        url (hub/url hub)
        folder (path/basename (or (first (folders/workspace-folder-paths)) ""))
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
                                   (= terminal-label choice) (terminals/run-in-terminal! "Claude Code" (first (folders/workspace-folder-paths))
                                                                                         (claude-code-lines url token))
                                   (= copy-label choice) (copy! (last (claude-code-lines url token))
                                                                "Copied the command that connects Claude Code. Run it in the workspace folder."))))))]
    (prompts/status-message-while!
     "$(sync~spin) Registering CodeCloud's hub with Claude Code"
     (-> (run-claude! ["mcp" "get" server-name])
             (task/then (fn [{:keys [exit out] :as found}]
                          (cond
                            (nil? exit) found
                            (and (zero? exit) (string/includes? out url) (string/includes? out token)) :registered
                            :else (-> (run-claude! ["mcp" "remove" server-name "--scope" "local"])
                                      (task/then (fn [_]
                                                   (run-claude! ["mcp" "add" "--transport" "http" "--scope" "local" server-name url
                                                                 "--header" (str "Authorization: Bearer " token)])))
                                      (task/then (fn [{:keys [exit] :as added}] (if (= 0 exit) :added added)))))))
             (task/then (fn [outcome]
                          (case outcome
                            :registered (offer-start! (str "Claude Code already reaches CodeCloud's hub from " folder ". "
                                                           "Claude Code started there connects as it starts."))
                            :added (offer-start! (str "Claude Code reaches CodeCloud's hub from " folder " now. "
                                                      "Claude Code started there connects as it starts."))
                            (failed! outcome))))))))

(defn- act!
  "Carries out one choice from Connect an Agent."
  [{:keys [channel] :as host} [action & details]]
  (case action
    :register-claude-code (register-claude-code! host)
    :start-claude-code (start-claude-code!)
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
  "Offers the ways to connect an agent to the hub and carries out the one
  chosen."
  [{:keys [agents] :as host}]
  (let [current @agents]
    (task/then (prompts/choose "Connect an agent to CodeCloud"
                               (connect-placeholder current)
                               (if (= :serving (:status current)) (serving-choices current) (stopped-choices current)))
               (fn [choice]
                 (when choice (act! host choice))))))
