(ns vscode-shells
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- keyboard [frame] (.-keyboard (.page frame)))

(defn- terminal-text [frame]
  (p/let [found (dom/texts frame ".hud-repl .session-view.is-terminal .xterm-rows")]
    (string/join "\n" found)))

(defn- log-text [frame]
  (p/let [found (dom/texts frame ".hud-repl .session-view.is-log:visible .repl-log")]
    (string/join "\n" found)))

(defn- open-menu! [frame]
  (p/do (dom/click! frame ".hud-repl .repl-add")
        (wait/until #(p/let [found (dom/texts frame ".repl-menu-item")] (when (seq found) found)) 5000)))

;; Node prints the same words in bash, zsh, PowerShell, and cmd, and the
;; command's own echo never holds them.
(defn- printing [word]
  (str "node -e \"console.log('" word "-' + 6 * 7)\""))

(defn- pty-shell [frame]
  (p/let [_ (dom/click! frame ".repl-button")
          _ (wait/until #(dom/has-class? frame ".hud-repl" "is-open") 10000)
          items (open-menu! frame)
          _ (dom/click-text! frame ".repl-menu-item" "Shell")
          drawn (wait/until #(dom/present? frame ".hud-repl .session-view.is-terminal .xterm") 15000)
          prompted (wait/until #(p/let [text (terminal-text frame)] (seq (string/trim text))) 20000)
          _ (dom/click! frame ".hud-repl .terminal-host:visible")
          _ (.type (keyboard frame) (printing "pty") #js {:delay 20})
          _ (.press (keyboard frame) "Enter")
          answered (wait/until #(p/let [text (terminal-text frame)] (string/includes? text "pty-42")) 20000)]
    (check! "the + menu offers a shell and Claude Code"
            (and (some #(string/includes? % "Shell") items) (some #(string/includes? % "Claude Code") items))
            items)
    (check! "a shell tab runs in VS Code's node-pty and draws as a terminal" (and drawn prompted))
    (check! "what the shell prints shows in the terminal" answered)))

(defn- claude-code
  "The hub isn't registered, so only what the start gives Claude Code can
  connect it."
  [frame config-file]
  (p/let [_ (open-menu! frame)
          _ (dom/click-text! frame ".repl-menu-item" "Claude Code")
          counted (wait/until #(p/let [text (dom/text frame ".agents-count")] (when (= "1" text) text)) 40000)
          running (wait/until #(p/let [text (terminal-text frame)] (string/includes? text "connected to CodeCloud's hub")) 10000)]
    (check! "Claude Code started in a shell tab connects to the hub, registered or not"
            (and (= "1" counted) (nil? (agent/registration config-file)))
            counted)
    (check! "its terminal shows it running" running)))

(defn- joined [page frame]
  (p/let [_ (vscode/run-command! page "Terminal: Create New Terminal")
          _ (wait/until #(dom/present? page ".terminal-wrapper .xterm") 20000)
          ;; Shell integration starts a moment after the terminal does.
          _ (wait/pause 4000)
          _ (open-menu! frame)
          offered (wait/until #(p/let [found (dom/texts frame ".repl-menu-heading")] (some #{"VS Code terminals"} found)) 5000)
          _ (.click (.last (.locator frame ".repl-menu-item")))
          _ (wait/until #(dom/visible? frame ".hud-repl .session-view.is-log:visible .repl-input") 10000)
          ;; The tab takes commands once shell integration answers or its wait ends.
          _ (wait/pause 5000)
          _ (dom/click! frame ".hud-repl .session-view.is-log:visible .repl-input")
          _ (.type (keyboard frame) (printing "joined") #js {:delay 20})
          _ (.press (keyboard frame) "Enter")
          answered (wait/until #(p/let [text (log-text frame)] (string/includes? text "joined-42")) 20000)
          _ (.type (keyboard frame) "less README.md" #js {:delay 20})
          _ (.press (keyboard frame) "Enter")
          sent (wait/until #(p/let [text (log-text frame)] (string/includes? text "runs in VS Code's terminal")) 10000)
          log (log-text frame)]
    (check! "the + menu lists the terminals VS Code has open" (some? offered))
    (check! "a tab joined to one reads what its commands print" answered log)
    (check! "a program that draws over the screen runs in VS Code's terminal instead" sent)))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           editor (vscode/launch! folder settings options)
           page (:page editor)
           frame (vscode/enter-cloud! page)]
     (p/do (pty-shell frame)
           (claude-code frame config-file)
           (joined page frame)))))
