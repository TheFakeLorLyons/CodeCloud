(ns harness-agents
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- counting [page]
  (p/let [counted (wait/until #(p/let [text (dom/text page ".agents-count")] (when (= "2" text) text)) 5000)]
    (check! "the toolbar counts the agents present" (= "2" counted) counted)))

(defn- pane [page]
  (p/let [_ (dom/click! page ".agents-button")
          opened (harness/state-becomes! page [:open-panes :coworkers] some?)
          names (wait/until #(p/let [found (dom/texts page ".hud-coworkers .coworker-name")] (when (= 2 (count found)) found)) 5000)
          initials (dom/texts page ".hud-coworkers .coworker-initials")
          places (dom/texts page ".hud-coworkers .coworker-place")
          doing (dom/texts page ".hud-coworkers .coworker-doing")
          notes (dom/texts page ".hud-coworkers .coworker-pin")]
    (check! "the agents button opens the Coworkers pane" (some? opened))
    (check! "the pane lists each agent by name" (= #{"Claude Code" "opencode"} (set names)) names)
    (check! "each agent wears its initials" (= #{"CC" "Op"} (set initials)) initials)
    (check! "each agent shows where it works, a way there" (some #(= "src/orchard/core.clj, line 5" %) places) places)
    (check! "an agent's intent shows" (some #(= "Intends tidying clamp" %) doing) doing)
    (check! "an agent's pin shows with its note" (some #(string/includes? % "grow repeats plant") notes) notes)))

(defn- following [page]
  (p/let [_ (.click (.first (.locator page ".hud-coworkers .coworker-follow")))
          followed (harness/state-becomes! page [:presence :following] some?)
          chip (wait/until #(dom/visible? page ".hud-title .following-chip") 5000)
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          core (harness/screen-of page "orchard.core")
          _ (dom/evaluate page "() => document.activeElement && document.activeElement.blur()")
          _ (.press (.-keyboard page) "Escape")
          _ (.press (.-keyboard page) "Escape")
          stopped (harness/state-becomes! page [:presence :following] nil?)]
    (check! "Follow follows the agent" (some? followed) followed)
    (check! "the title says who is followed" chip)
    (check! "following flies to the agent's place" (and core (< (js/Math.hypot (- (first core) 640) (- (second core) 400)) 300)) core)
    (check! "Escape stops following" (nil? stopped) stopped)))

(defn- reporting [page]
  (p/let [_ (dom/click! page ".agents-button")
          _ (harness/state-becomes! page [:open-panes :coworkers] some?)
          levels (dom/texts page ".hud-coworkers .reporting-level")
          before (harness/state-at page [:agents :reporting])
          _ (.click (.last (.locator page ".hud-coworkers .reporting-level")))
          after (harness/state-becomes! page [:agents :reporting] #(not= before %))]
    (check! "the pane offers reporting levels" (>= (count levels) 2) levels)
    (check! "choosing one tells the hub" (not= before after) [before after])))

(defn- leaving [page]
  (p/let [_ (harness/deliver! page {:type :host/presence
                                    :agents [{:id "session-1" :name "Claude Code" :client "claude-code" :initials "CC" :hue 235
                                              :since (- (js/Date.now) 600000) :last-at (js/Date.now) :present? true
                                              :place {:path "src/orchard/core.clj" :line 5} :doing "reading core.clj"
                                              :reads [] :changes []}]
                                    :pins []})
          counted (wait/until #(p/let [text (dom/text page ".agents-count")] (when (= "1" text) text)) 5000)
          names (wait/until #(p/let [found (dom/texts page ".hud-coworkers .coworker-name")] (when (= 1 (count found)) found)) 5000)]
    (check! "an agent that leaves drops from the count" (= "1" counted) counted)
    (check! "and from the pane" (= ["Claude Code"] names) names)))

(defn- connecting [chromium]
  (p/let [page (harness/open! chromium {:data "orchard" :sky "night"})
          _ (harness/still! page)
          _ (dom/click! page ".agents-button")
          starts (wait/until #(p/let [found (dom/texts page ".hud-coworkers .coworkers-start")] (when (seq found) found)) 5000)
          _ (dom/click! page ".hud-coworkers .coworkers-await")
          awaiting (harness/state-becomes! page [:presence :awaiting] some?)
          _ (dom/click! page ".hud-title .following-connect")
          asked (wait/until #(p/let [types (harness/sent page)] (some #{:view/connect-agent} types)) 5000)
          hub (harness/state-becomes! page [:agents :agents] #(= 1 (count %)))
          ;; The harness's pretend agent joins the hub alone; its presence
          ;; arrives as a real agent's would once it reads or announces.
          _ (harness/deliver! page {:type :host/presence
                                    :agents [{:id "session-9" :name "Claude Code" :client "claude-code" :initials "CC" :hue 235
                                              :since (js/Date.now) :last-at (js/Date.now) :present? true
                                              :place {:path "src/orchard/soil.clj" :line 4} :doing "reading soil.clj"
                                              :reads [] :changes []}]
                                    :pins []})
          counted (wait/until #(p/let [text (dom/text page ".agents-count")] (when (= "1" text) text)) 5000)
          followed (harness/state-becomes! page [:presence :following] some?)
          _ (dom/click! page ".agents-button")
          names (wait/until #(p/let [found (dom/texts page ".hud-coworkers .coworker-name")] (when (seq found) found)) 5000)]
    (check! "with no agent, the pane offers to start Claude Code here" (some #(string/includes? % "Start Claude Code here") starts) starts)
    (check! "Follow the next agent to connect waits for one" (some? awaiting))
    (check! "Connect an agent under the cloud's name asks the host for one" (some? asked))
    (check! "the hub lists the agent connected" (= 1 (count hub)) hub)
    (check! "once the agent shows up, the toolbar counts it" (= "1" counted) counted)
    (check! "and the cloud follows the agent that connected" (some? followed))
    (check! "and lists it" (some #(string/includes? % "Claude Code") names) names)
    (check! "that page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night" :presence "demo"})
           _ (harness/still! page)]
     (p/do (counting page)
           (pane page)
           (following page)
           (reporting page)
           (leaving page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (connecting chromium)))))
