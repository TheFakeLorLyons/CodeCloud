(ns harness-repl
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
          _ (dom/evaluate page "() => document.activeElement.dispatchEvent(
                new KeyboardEvent('keydown', {key: 'Enter', isComposing: true, bubbles: true, cancelable: true}))")
          kept (.inputValue (.locator page ".hud-repl .repl-input"))
          _ (.press (keyboard page) "Enter")
          answered (wait/until #(p/let [values (dom/texts page ".hud-repl .repl-line.is-value")] (some #{"3"} values)) 5000)]
    (check! "the Enter that takes an input method's word sends nothing" (= "(+ 1 2)" kept) kept)
    (check! "code typed into the pane evaluates there" (some? answered))))

(defn- from-a-page [page]
  (p/let [_ (.press (keyboard page) "Escape")
          _ (harness/lift-page! page "orchard.harvest" "harvest")
          [x y] (harness/point-of page "orchard.harvest" harvest-path 3 8)
          _ (.click (.-mouse page) x y)
          edited-path (harness/state-becomes! page [:editing :path] #(= harvest-path %))
          _ (.press (keyboard page) "Alt+Enter")
          tags (wait/until #(p/let [found (dom/texts page ".inline-result")]
                              (when (some (fn [tag] (string/includes? tag "orchard.harvest/basket")) found) found))
                           10000)
          echoed (wait/until #(p/let [text (log-text page)] (when (string/includes? text "(defn basket") text)) 5000)
          prompt (dom/text page ".hud-repl .repl-prompt")
          _ (.press (keyboard page) "Escape")
          cleared (wait/until #(p/let [found (dom/count-of page ".inline-result:visible")] (zero? found)) 5000)]
    (check! "a click into the page's code edits its file" (= harvest-path edited-path) edited-path)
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

(defn- hiding-the-cloud
  "VS Code gives the window of a hidden tab no size."
  [page]
  (p/let [_ (dom/click! page ".hud-repl .terminal-host")
          before (dom/box page ".hud-repl")
          window-size (.viewportSize page)
          ;; The page hears of a new size with its next frame.
          drawn "() => new Promise(done => requestAnimationFrame(() => requestAnimationFrame(() => done(innerWidth))))"
          _ (.setViewportSize page #js {:width 1 :height 1})
          _ (wait/until #(p/let [width (dom/evaluate page drawn)] (= 1 width)) 5000)
          _ (.setViewportSize page window-size)
          _ (wait/until #(p/let [width (dom/evaluate page drawn)] (not= 1 width)) 5000)
          same? (wait/until #(p/let [after (dom/box page ".hud-repl")] (= before after)) 5000)
          after (dom/box page ".hud-repl")]
    (check! "a pane that was clicked in has its size and place again once the cloud's tab shows again" same? [before after])))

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

(defn- claude-code
  "The + menu starts one shell tab, then only shows it."
  [page]
  (p/let [first-tab "tab-1"
          _ (dom/click! page ".hud-repl .repl-add")
          _ (dom/click-text! page ".repl-menu-item" "Claude Code")
          tabs (harness/state-becomes! page [:repl :tabs] #(= 2 (count %)))
          claude-tab (second tabs)
          waiting (harness/state-becomes! page [:presence :awaiting :tab] #(= claude-tab %))
          _ (.click (.first (.locator page ".hud-repl .repl-tab-select")))
          _ (harness/state-becomes! page [:repl :active] #(= first-tab %))
          _ (dom/click! page ".hud-repl .repl-add")
          _ (dom/click-text! page ".repl-menu-item" "Claude Code")
          starting (harness/state-becomes! page [:repl :active] #(= claude-tab %))
          tabs-while-starting (harness/state-at page [:repl :tabs])
          _ (harness/deliver! page {:type :host/presence
                                    :agents [{:id "session-7" :name "Claude Code" :client "claude-code" :initials "CC" :hue 235
                                              :since (js/Date.now) :last-at (js/Date.now) :present? true :place nil
                                              :doing nil :reads [] :changes []}]
                                    :pins []})
          linked (harness/state-becomes! page [:presence :tab-agents claude-tab] #(= "session-7" %))
          _ (dom/evaluate page "() => document.activeElement && document.activeElement.blur()")
          _ (.press (keyboard page) "Escape")
          _ (.press (keyboard page) "Escape")
          _ (harness/state-becomes! page [:presence :following] nil?)
          _ (.click (.first (.locator page ".hud-repl .repl-tab-select")))
          _ (harness/state-becomes! page [:repl :active] #(= first-tab %))
          _ (dom/click! page ".hud-repl .repl-add")
          _ (dom/click-text! page ".repl-menu-item" "Claude Code")
          connected (harness/state-becomes! page [:repl :active] #(= claude-tab %))
          tabs-once-connected (harness/state-at page [:repl :tabs])
          following (harness/state-becomes! page [:presence :following] #(= "session-7" %))]
    (check! "Claude Code starts in a shell tab that the cloud waits on" (= claude-tab waiting) [tabs waiting])
    (check! "while it starts, another click shows its tab and opens no other"
            (and (= claude-tab starting) (= tabs tabs-while-starting))
            [starting tabs-while-starting])
    (check! "the agent that connects is the tab's" (= "session-7" linked) linked)
    (check! "once it connected, a click shows its tab, opens no other, and follows it"
            (and (= claude-tab connected) (= tabs tabs-once-connected) (= "session-7" following))
            [connected tabs-once-connected following])))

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
           (hiding-the-cloud page)
           (closing page)
           (pinning page)
           (claude-code page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
