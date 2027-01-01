(ns vscode-agents
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- log-has? [editor text]
  (string/includes? (vscode/extension-log editor) text))

(defn- shell-text [frame]
  (p/let [rows (dom/texts frame ".hud-repl .xterm-rows")]
    (string/replace (string/join " " rows) #"\s+" " ")))

(defn- shell-shows? [frame words]
  (wait/until #(p/let [text (shell-text frame)] (string/includes? text words)) 20000))

(defn- shell-has-keyboard? [frame]
  (dom/focused? frame "xterm-helper-textarea"))

(defn- into-shell!
  "Clicks until the shell has the keyboard. Where several VS Codes draw
  without a graphics card, Chromium can be seconds behind and give a click
  to VS Code's own window."
  [frame]
  (wait/until #(p/do (dom/click! frame ".hud-repl .terminal-host:visible")
                     (shell-has-keyboard? frame))
              20000))

(defn- type-line! [page frame line]
  (p/do (into-shell! frame)
        (.type (.-keyboard page) line #js {:delay 10})
        (.press (.-keyboard page) "Enter")))

(defn- standing-becomes! [frame words]
  ;; Claude Code counts as starting for 20 seconds.
  (wait/until #(p/let [text (dom/text frame ".talk-standing")] (when (string/includes? (str text) words) text)) 40000))

(defn- ways-to-connect
  "What the Coworkers pane's Connect an agent offers, once the pane lists an
  agent that isn't connected."
  [page frame]
  (p/let [_ (dom/click! frame ".agents-button")
          ;; Claude Code counts as starting for 20 seconds.
          _ (wait/until #(dom/visible? frame ".hud-coworkers .is-unconnected") 40000)
          _ (dom/click-text! frame ".coworkers-footer button" "Connect an agent")
          ;; A list that has closed keeps its rows, out of sight.
          rows (wait/until #(p/let [rows (vscode/quick-pick-rows page)]
                              (when (some (fn [row] (string/includes? row "Show the hub's log")) rows) rows))
                           10000)
          _ (.press (.-keyboard page) "Escape")
          _ (dom/click! frame ".agents-button")]
    (vec rows)))

(defn- running-already
  "Claude Code started by hand in a shell tab, before anything told it of the
  hub, gives a tour by its file, and is then connected from there."
  [page frame folder claude-command config-file]
  (let [;; By a function, as by an alias, so that the line typed doesn't name
        ;; it. On Windows only the line can tell.
        start-line (if process/windows? (str "& '" claude-command "'") (str "helper() { sh '" claude-command "'; }; helper"))
        tour-text (fn [card] (str "{:title \"Totals\" :cards [{:title \"How they add up\" :say \"By a fold.\"" card "}]}"))
        tour-path "tours/totals.tour.edn"]
    (p/let [_ (fixtures/write! folder tour-path (tour-text ""))
            _ (dom/click! frame ".repl-button")
            _ (wait/until #(dom/has-class? frame ".hud-repl" "is-open") 10000)
            _ (dom/click! frame ".hud-repl .repl-add")
            _ (dom/click-text! frame ".repl-menu-item" "Shell")
            _ (wait/until #(p/let [text (shell-text frame)] (seq (string/trim text))) 20000)
            ;; A prompt that is still being drawn takes no keys on a busy machine.
            _ (wait/pause 1000)
            ;; Claude Code keeps a registration for one folder alone.
            _ (type-line! page frame "cd src")
            _ (type-line! page frame start-line)
            runs (shell-shows? frame "runs without CodeCloud's hub")
            ways (ways-to-connect page frame)
            _ (dom/click! frame ".tours-button")
            _ (dom/click-text! frame ".tour-list button" "totals")
            _ (dom/click! frame ".overview-begin")
            seen (standing-becomes! frame "The agent (Claude Code) isn't on this tour yet")
            _ (fixtures/write! folder tour-path (tour-text " :replies [\"Each is added to the last.\"]"))
            answers (standing-becomes! frame "The agent (Claude Code) answers through the tour's file")
            _ (dom/click-text! frame ".talk-who .action-button" "Connect it")
            put (shell-shows? frame "/reload-plugins")
            ;; Without a click, as the notice says only to press Enter.
            ready (wait/until #(shell-has-keyboard? frame) 10000)
            _ (.press (.-keyboard page) "Enter")
            connects (shell-shows? frame "connected to CodeCloud's hub")
            shell-then (shell-text frame)
            counted (wait/until #(p/let [text (dom/text frame ".agents-count")] (when (= "1" text) text)) 15000)
            asks (wait/until #(p/let [labels (dom/texts frame ".talk-who .action-button")] (when (some #{"Ask a connected agent"} labels) labels)) 10000)
            _ (type-line! page frame "/exit")
            quits (when-not process/windows? (standing-becomes! frame "Answers come through the tour's file"))]
      (check! "the ways to connect an agent begin with the one that runs in a shell tab"
              (string/includes? (str (first ways)) "Claude Code, running in a shell tab") ways)
      (check! "an agent started in a shell tab is seen on a tour's card before it is connected" (and runs seen) [runs seen])
      (check! "and that it answers, when it answers in the tour's file" (some? answers))
      (check! "Connect it registers the hub and puts the command that takes it up in the agent's prompt" put shell-then)
      (check! "the shell has the keyboard then, and Enter connects the agent" (and ready connects) [ready connects shell-then])
      (check! "the agent that ran already is then connected" (and (= "1" counted) asks) [counted asks])
      (when-not process/windows?
        (check! "and no longer shown once it has quit" (some? quits)))
      (fs/rmSync config-file #js {:force true})
      ;; The steps after this start from a cloud without any of it.
      (p/do (dom/click! frame ".board-leave")
            (dom/click! frame ".tours-button")
            (dom/click! frame ".hud-repl .repl-tab.is-active .repl-tab-close")
            (dom/click! frame ".repl-button")
            (wait/until #(p/let [open? (dom/has-class? frame ".hud-repl" "is-open")] (not open?)) 5000)))))

(defn- registering [editor page config-file]
  (p/let [serving (vscode/hub-url editor)
          _ (check! "the agent hub serves on this computer" (string/starts-with? (str serving) "http://127.0.0.1") serving)
          _ (vscode/run-command! page "CodeCloud: Connect an Agent" "Register the hub with Claude Code")
          ;; Registering runs the claude command three times, to find,
          ;; remove, and add the hub, which takes a while on a busy machine.
          registered (wait/until #(agent/registration config-file) 90000)
          told (wait/until #(p/let [found (vscode/notifications page)]
                              (some (fn [text] (when (string/includes? text "reaches CodeCloud's hub") text)) found))
                           15000)]
    (check! "Connect an Agent registers the hub with Claude Code through its command"
            (and (string/starts-with? (str (:url registered)) "http://127.0.0.1") (seq (:token registered)))
            registered)
    (check! "a notification says Claude Code reaches the hub" (some? told))
    registered))

(defn- connecting [page frame registered]
  (p/let [session (agent/connect! registered)
          counted (wait/until #(p/let [text (dom/text frame ".agents-count")] (when (= "1" text) text)) 15000)
          _ (dom/click! frame ".agents-button")
          names (wait/until #(p/let [found (dom/texts frame ".hud-coworkers .coworker-name")] (when (seq found) found)) 10000)
          status (wait/until #(p/let [found (dom/evaluate page "() => [...document.querySelectorAll('.statusbar-item')].map(e => (e.getAttribute('aria-label') || '') + ' ' + e.textContent)")]
                                (some (fn [item] (when (re-find #"(?i)agent" item) item)) found))
                             10000)]
    (check! "a connected agent counts on the cloud's toolbar" (= "1" counted) counted)
    (check! "the Coworkers pane names it Claude Code" (some #(string/includes? % "Claude Code") names) names)
    (check! "VS Code's status bar counts it too" (some? status) status)
    session))

(defn- announcing [frame session]
  (p/let [_ (agent/call-tool! session "announce_work" {"intent" "tidying total" "file" "src/demo/util.cljc" "line" 4})
          place (wait/until #(p/let [found (dom/texts frame ".hud-coworkers .coworker-place")]
                               (some (fn [text] (when (string/includes? text "src/demo/util.cljc") text)) found))
                            10000)]
    (check! "announced work shows where the agent works" (some? place) place)))

(defn- crediting [editor folder]
  (p/let [_ (fixtures/write! folder "src/demo/util.cljc"
                             (str (fixtures/read-text folder "src/demo/util.cljc") "\n(defn halve [value]\n  (/ value 2))\n"))
          credited (wait/until #(log-has? editor "Claude Code changed src/demo/util.cljc") 20000)]
    (check! "a change the agent writes goes to it by name" credited (vscode/extension-log editor))))

(defn- typing
  "The first keystroke after a save is the hard case, since VS Code marks
  the file unsaved a moment later."
  [editor page folder]
  (p/let [_ (vscode/open-file! page "src/demo/core.cljc")
          _ (wait/pause 1000)
          before (vscode/extension-log editor)
          _ (.press (.-keyboard page) "Control+End")
          _ (.type (.-keyboard page) "\n;; typed in VS Code" #js {:delay 20})
          _ (.press (.-keyboard page) "Control+s")
          _ (wait/pause 3500)
          _ (.type (.-keyboard page) "\n;; typed again after saving" #js {:delay 20})
          _ (.press (.-keyboard page) "Control+s")
          _ (wait/pause 4000)
          after (vscode/extension-log editor)
          ;; With the file open and saved, VS Code reloads it when the agent writes.
          _ (fixtures/write! folder "src/demo/core.cljc" (str (fixtures/read-text folder "src/demo/core.cljc") "\n;; written by the agent\n"))
          reloaded (wait/until #(string/includes? (subs (vscode/extension-log editor) (count after)) "changed src/demo/core.cljc") 15000)]
    (check! "typing in VS Code's editor goes to no agent, the first keystroke after a save included"
            (not (string/includes? (subs after (count before)) "changed src/demo/core.cljc"))
            (subs after (count before)))
    (check! "an agent's write to a file open in VS Code still goes to an agent" reloaded)))

(defn- making [editor page frame folder]
  (p/let [_ (dom/click! frame ".new-file-button")
          _ (vscode/answer-input! page "The file's path within the cloud's folder" "src/demo/fresh.cljc")
          made (wait/until #(fs/existsSync (path/join folder "src/demo/fresh.cljc")) 15000)
          logged (wait/until #(log-has? editor "Made src/demo/fresh.cljc") 10000)
          _ (wait/pause 3000)]
    (check! "the cloud's new file button makes the file" made)
    (check! "a file the cloud makes goes to no agent"
            (and logged (not (log-has? editor "changed src/demo/fresh.cljc")))
            (vscode/extension-log editor))))

(defn- quitting [frame session]
  (p/let [_ (agent/close! session)
          gone (wait/until #(p/let [text (dom/text frame ".agents-count")] (string/blank? text)) 20000)]
    (check! "an agent that quits leaves the count" gone)))

(defn- asking
  "Registering the hub leads to starting Claude Code too."
  [page frame]
  (p/let [_ (dom/click! frame ".tours-button")
          _ (.fill (.locator frame ".hud-tours .compose-input") "how totals work")
          _ (dom/click! frame ".ask-agent")
          _ (vscode/pick-choice! page "Register the hub with Claude Code")
          _ (dom/click-text! page ".notifications-toasts .monaco-button" "Start Claude Code Here")
          started (wait/until #(p/let [text (shell-text frame)] (string/includes? text "connected to CodeCloud's hub")) 60000)
          _ (wait/until #(p/let [text (shell-text frame)] (string/includes? text "It was asked: Give me a tour")) 5000)
          shown (shell-text frame)]
    (check! "Claude Code started once the hub is registered is asked for the tour"
            (and started (string/includes? shown "how totals work")) shown)))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           editor (vscode/launch! folder settings options)
           page (:page editor)
           frame (vscode/enter-cloud! page)
           _ (running-already page frame folder (get settings "codecloud.agents.claudeCommand") config-file)
           registered (registering editor page config-file)
           session (connecting page frame registered)]
     (p/do (announcing frame session)
           (crediting editor folder)
           (typing editor page folder)
           (p/let [cloud (vscode/enter-cloud! page)]
             (p/do (making editor page cloud folder)
                   (quitting cloud session)
                   (asking page cloud)))))))
