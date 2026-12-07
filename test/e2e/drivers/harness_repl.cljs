(ns harness-repl
  "The REPL pane and shell tabs."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def harvest-path "src/orchard/harvest.clj")

(defn- keyboard [page] (.-keyboard page))

(defn- log-text [page]
  (p/let [found (dom/texts page ".hud-repl .repl-log")]
    (string/join "\n" found)))

(defn- opening [page]
  (p/let [_ (.press (keyboard page) "r")
          opened (harness/state-becomes! page [:repl :open?] true?)
          status (harness/state-becomes! page [:repl :sessions "tab-1" :status] #(= :connected %))
          shown (wait/until #(dom/has-class? page ".hud-repl" "is-open") 10000)
          logged (wait/until #(p/let [text (log-text page)] (when (string/includes? text "Harness REPL") text)) 5000)]
    (check! "R opens the REPL pane" (and opened shown))
    (check! "its first tab connects" (= :connected status) status)
    (check! "the log says where it connected" (some? logged) logged)))

(defn- typing [page]
  (p/let [_ (dom/click! page ".hud-repl .repl-input")
          _ (.type (keyboard page) "(+ 1 2)" #js {:delay 20})
          _ (.press (keyboard page) "Enter")
          answered (wait/until #(p/let [values (dom/texts page ".hud-repl .repl-line.is-value")] (some #{"3"} values)) 5000)]
    (check! "code typed into the pane evaluates there" (some? answered))))

(defn- from-a-page [page]
  (p/let [_ (.press (keyboard page) "Escape")
          _ (harness/fly-to! page "orchard.harvest" "harvest")
          [x y] (harness/point-of page "orchard.harvest" harvest-path 3 8)
          _ (.click (.-mouse page) x y)
          _ (harness/state-becomes! page [:editing :path] #(= harvest-path %))
          _ (.press (keyboard page) "Alt+Enter")
          tags (wait/until #(p/let [found (dom/texts page ".inline-result")]
                              (when (some (fn [tag] (string/includes? tag "orchard.harvest/basket")) found) found))
                           10000)
          echoed (wait/until #(p/let [text (log-text page)] (when (string/includes? text "(defn basket") text)) 5000)
          prompt (dom/text page ".hud-repl .repl-prompt")
          _ (.press (keyboard page) "Escape")
          cleared (wait/until #(p/let [found (dom/count-of page ".inline-result:visible")] (zero? found)) 5000)]
    (check! "Alt+Enter shows the top-level form's value on the page" (some? tags) tags)
    (check! "the pane echoes the form evaluated from the page" (some? echoed))
    (check! "the prompt follows the page edited" (string/includes? (str prompt) "orchard.harvest") prompt)
    (check! "Escape takes the results away before it stops editing" cleared)
    (.press (keyboard page) "Escape")))

(defn- menu [page]
  (p/let [_ (dom/click! page ".hud-repl .repl-add")
          items (wait/until #(p/let [found (dom/texts page ".repl-menu-item")] (when (seq found) found)) 5000)]
    (check! "the + menu offers a shell and Claude Code"
            (and (some #(string/includes? % "Shell") items) (some #(string/includes? % "Claude Code") items))
            items)
    items))

(defn- terminal-text [page]
  (p/let [found (dom/texts page ".hud-repl .session-view.is-terminal .xterm-rows")]
    (string/join "\n" found)))

(defn- shell [page]
  (p/let [_ (dom/click-text! page ".repl-menu-item" "Shell")
          tabs (harness/state-becomes! page [:repl :tabs] #(= 2 (count %)))
          drawn (wait/until #(dom/present? page ".hud-repl .session-view.is-terminal .xterm") 10000)
          _ (wait/until #(p/let [text (terminal-text page)] (string/includes? text "Harness terminal")) 5000)
          _ (dom/click! page ".hud-repl .terminal-host")
          _ (.type (keyboard page) "colors" #js {:delay 20})
          _ (.press (keyboard page) "Enter")
          echoed (wait/until #(p/let [text (terminal-text page)] (when (string/includes? text "colors") text)) 5000)
          _ (.type (keyboard page) "nothing-here" #js {:delay 20})
          _ (.press (keyboard page) "Enter")
          answered (wait/until #(p/let [text (terminal-text page)] (string/includes? text "command not found")) 5000)]
    (check! "Shell adds a tab" (= 2 (count tabs)) tabs)
    (check! "a shell tab draws as a terminal" drawn)
    (check! "keys typed into the terminal reach the shell and echo" (some? echoed))
    (check! "the shell's answer shows in the terminal" answered)))

(defn- closing [page]
  (p/let [_ (dom/click! page ".hud-repl .repl-tab-select")
          _ (harness/state-becomes! page [:repl :active] #(= "tab-1" %))
          _ (dom/click! page ".hud-repl .repl-disconnect")
          disconnected (harness/state-becomes! page [:repl :sessions "tab-1" :status] #(= :disconnected %))
          close-buttons (dom/count-of page ".hud-repl .repl-tab-close")
          _ (.click (.last (.locator page ".hud-repl .repl-tab-close")))
          tabs (harness/state-becomes! page [:repl :tabs] #(= 1 (count %)))]
    (check! "the disconnect button disconnects the tab" (= :disconnected disconnected) disconnected)
    (check! "each tab has a close button" (= 2 close-buttons) close-buttons)
    (check! "closing a tab removes it" (= 1 (count tabs)) tabs)))

(defn- pinning [page]
  (p/let [offered (wait/until #(dom/visible? page ".hud-repl .repl-connect") 5000)
          _ (dom/click! page ".hud-repl .repl-connect")
          reconnected (harness/state-becomes! page [:repl :sessions "tab-1" :status] #(= :connected %))
          _ (check! "a disconnected tab offers Connect, which connects it again" (and offered (= :connected reconnected))
                    {:offered offered :status reconnected})
          _ (dom/click! page ".hud-repl .repl-pin")
          pinned (harness/state-becomes! page [:grid :cells] #(some (fn [cell] (some (fn [tab] (= "tab-1" (:id tab))) (:tabs cell))) %))
          pane-closed (harness/state-becomes! page [:repl :open?] false?)
          _ (.press (keyboard page) "r")
          elsewhere (wait/until #(dom/visible? page ".hud-repl .repl-bring-back") 5000)
          _ (dom/click! page ".hud-repl .repl-bring-back")
          back (harness/state-becomes! page [:grid :cells] #(not-any? (fn [cell] (some (fn [tab] (= "tab-1" (:id tab))) (:tabs cell))) %))]
    (check! "the pin button moves the session into a grid cell and closes the pane" (and (some? pinned) (false? pane-closed)))
    (check! "the pane, opened again, offers to bring the session back" elsewhere)
    (check! "Bring it back here takes it out of the grid" (some? back))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night" :shells "terminal"})
           _ (harness/still! page)]
     (p/do (opening page)
           (typing page)
           (from-a-page page)
           (menu page)
           (shell page)
           (closing page)
           (pinning page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
