(ns vscode-agents
  "Agents, with a stand-in for Claude Code."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- log-has? [editor text]
  (string/includes? (vscode/extension-log editor) text))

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
  "VS Code marks a saved file unsaved a moment after the keystroke that
  changes it, so the first keystroke after a save is the hard case."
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
          _ (vscode/quick-input-asking! page "The file's path within the cloud's folder")
          _ (.press (.-keyboard page) "Control+a")
          _ (.type (.-keyboard page) "src/demo/fresh.cljc" #js {:delay 10})
          _ (.press (.-keyboard page) "Enter")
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

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           editor (vscode/launch! folder settings options)
           page (:page editor)
           frame (vscode/enter-cloud! page)
           registered (registering editor page config-file)
           session (connecting page frame registered)]
     (p/do (announcing frame session)
           (crediting editor folder)
           (typing editor page folder)
           (p/let [cloud (vscode/enter-cloud! page)]
             (p/do (making editor page cloud folder)
                   (quitting cloud session)))))))
