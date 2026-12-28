(ns harness-menus
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- menu-items [page]
  (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")] (when (seq found) found)) 5000))

(defn- sent-count [page message-type]
  (p/let [types (harness/sent page)]
    (count (filter #{message-type} types))))

(defn- page-menu [page]
  (p/let [_ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.harvest" :x 500 :y 300}])
          items (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Run a command")
          commands (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")]
                                  (when (some (fn [label] (string/includes? label "command palette")) found) found))
                               5000)
          ran-before (sent-count page :view/run-page-command)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Calva: Load/Evaluate")
          ran (wait/until #(p/let [ran-now (sent-count page :view/run-page-command)] (> ran-now ran-before)) 5000)
          _ (harness/dispatch! page [:open-menu {:kind :page-commands :id "orchard.harvest" :x 500 :y 300}])
          _ (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Open the command palette")
          asked (wait/until #(p/let [types (harness/sent page)] (some #{:view/pick-page-command} types)) 5000)]
    (check! "a page's menu offers its commands, a new file beside it, and ways to show it"
            (every? (fn [wanted] (some #(string/includes? % wanted) items))
                    ["Fly to it" "Run a command" "New file beside it" "Show only it and its neighbors" "Hide it"])
            items)
    (check! "the cloud file's commands come before those of VS Code's settings"
            (= ["Note the place" "Clay: show this file"] (filter #{"Note the place" "Clay: show this file"} items)) items)
    (check! "a page of code offers no preview" (not-any? #(string/includes? % "Open its preview") items) items)
    (check! "Run a command lists the commands featured for a Clojure page, then the command palette"
            (and (string/includes? (first commands) "Calva: Load/Evaluate")
                 (some #(string/includes? % "Clay Make File") commands)
                 (not-any? #(string/includes? % "Jack-In") commands)
                 (string/includes? (last commands) "Open the command palette"))
            commands)
    (check! "a featured command runs for the page" (true? ran))
    (check! "the command palette asks the host for every command" (some? asked))))

(defn- sky-commands [page]
  (p/let [_ (harness/dispatch! page [:open-menu {:kind :sky :x 400 :y 300}])
          _ (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Run a command")
          commands (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")]
                                  (when (some (fn [label] (string/includes? label "command palette")) found) found))
                               5000)
          ran-before (sent-count page :view/run-command)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Jack-In")
          ran (wait/until #(p/let [ran-now (sent-count page :view/run-command)] (> ran-now ran-before)) 5000)]
    (check! "the sky's Run a command offers starting a REPL in the root, then the command palette"
            (and (some #(string/includes? % "Start a Project REPL and Connect (aka Jack-In) in root") commands)
                 (string/includes? (last commands) "Open the command palette"))
            commands)
    (check! "a command featured for the sky runs without a file" (true? ran))))

(defn- previews [chromium]
  (p/let [page (harness/open! chromium {:data "polyglot" :sky "night"})
          _ (harness/still! page)
          _ (harness/dispatch! page [:open-menu {:kind :page :id "web/index.html" :x 500 :y 300}])
          items (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Open its preview")
          opened (wait/until #(p/let [windows (harness/state-at page [:windows])]
                                (some (fn [{:keys [kind source]}] (when (= [:html "web/index.html"] [kind source]) source))
                                      windows))
                             5000)]
    (check! "an HTML page offers its preview" (some #(string/includes? % "Open its preview") items) items)
    (check! "Open its preview opens the page in a window" (some? opened))
    (p/let [_ (harness/dispatch! page [:pin {:kind :page :id "app.core"}])
            _ (harness/dispatch! page [:open-menu {:kind :page :id "web/index.html" :x 500 :y 300}])
            _ (menu-items page)
            _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Pin next to its preview")
            paired (wait/until #(p/let [cells (harness/state-at page [:grid :cells])]
                                  (when (= [:page :window] (map (fn [{:keys [tabs active]}] (:kind (get tabs active))) (take 2 cells)))
                                    cells))
                               5000)
            window-id (get-in (vec paired) [1 :tabs 0 :id])
            _ (harness/dispatch! page [:open-menu {:kind :window :id window-id :x 500 :y 300}])
            window-items (menu-items page)
            _ (.press (.-keyboard page) "Escape")]
      (check! "Pin next to its preview puts the page and its preview side by side, ahead of the cell there"
              (and paired (= "web/index.html" (get-in (vec paired) [0 :tabs 0 :id])) (= 3 (count paired)))
              paired)
      (check! "and the preview's menu offers the way back" (some #(string/includes? % "Pin next to its source") window-items)
              window-items))
    (check! "the polyglot page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(defn- chord [page]
  (p/let [[x y] (harness/screen-of page "orchard.fruit")
          _ (.move (.-mouse page) x y)
          sent-before (harness/sent page)
          _ (.press (.-keyboard page) "Control+Alt+r")
          asked (wait/until #(p/let [types (harness/sent page)]
                               (> (count (filter #{:view/pick-page-command} types))
                                  (count (filter #{:view/pick-page-command} sent-before))))
                            5000)]
    (check! "Ctrl+Alt+R over a page offers its commands" asked)))

(defn- hiding [page]
  (p/let [before (harness/state-at page [:visible-ids])
          _ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.weather" :x 500 :y 300}])
          _ (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Hide it")
          fewer (harness/state-becomes! page [:visible-ids] #(not (some #{"orchard.weather"} %)))
          _ (harness/dispatch! page [:clear-filter])
          _ (harness/state-becomes! page [:visible-ids] #(= (count before) (count %)))
          _ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.harvest" :x 500 :y 300}])
          _ (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Show only it and its neighbors")
          neighbors (harness/state-becomes! page [:visible-ids] #(< (count %) (count before)))
          _ (harness/dispatch! page [:clear-filter])]
    (check! "Hide it hides the page" (not (some #{"orchard.weather"} fewer)) (count fewer))
    (check! "Show only it and its neighbors keeps the page and what it uses"
            (and (some #{"orchard.harvest"} neighbors) (some #{"orchard.util"} neighbors) (< (count neighbors) (count before)))
            neighbors)))

(defn- folder-menu [page]
  (p/let [_ (harness/dispatch! page [:open-menu {:kind :folder :path "src/orchard" :x 500 :y 300}])
          items (menu-items page)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Run a command")
          commands (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")]
                                  (when (some (fn [label] (string/includes? label "command palette")) found) found))
                               5000)
          ran-before (sent-count page :view/run-command)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Jack-In")
          ran (wait/until #(p/let [ran-now (sent-count page :view/run-command)] (> ran-now ran-before)) 5000)]
    (check! "a folder's menu offers a new file in it, its commands, and ways to show it"
            (every? (fn [wanted] (some #(string/includes? % wanted) items))
                    ["New file in this folder" "Run a command" "Show only this folder" "Hide this folder"])
            items)
    (check! "its Run a command starts a REPL in that folder" (some #(string/includes? % "Jack-In) in src/orchard") commands)
            commands)
    (check! "which the host is asked to run" (true? ran))))

(defn- ignored [page]
  (p/let [_ (dom/click! page ".views-button")
          _ (harness/state-becomes! page [:open-panes :views] some?)
          _ (dom/click! page ".hud-views .ignored-section .section-toggle")
          opened (harness/state-becomes! page [:ignored-open?] true?)
          entries (wait/until #(p/let [found (dom/texts page ".hud-views .ignored-list .visibility-name")] (when (seq found) found)) 5000)
          reasons (dom/evaluate page "() => [...document.querySelectorAll('.hud-views .ignored-list [title]')].map(e => e.title)")
          _ (dom/click! page ".hud-views .ignored-list .tree-row:has-text('target') .tree-disclosure")
          inside (wait/until #(p/let [found (dom/texts page ".hud-views .ignored-list .visibility-name")]
                                (when (some (fn [entry] (string/includes? entry "generated")) found) found))
                             5000)
          notes-row ".hud-views .ignored-list .visibility-row:has-text('notes.md')"
          _ (dom/click! page (str notes-row " .visibility-toggle"))
          chosen (harness/state-becomes! page [:shown-ignored] (fn [paths] (some #(string/includes? % "notes.md") paths)))
          lit (wait/until #(p/let [found (dom/classes page notes-row)] (not (contains? found "is-off"))) 5000)]
    (check! "Ignored, at the foot of the Views pane, opens" (true? opened))
    (check! "it lists what git, CodeCloud, and the cloud's reading leave out"
            (every? (fn [wanted] (some #(string/includes? % wanted) entries)) ["target" ".cpcache" "notes.md"]) entries)
    (check! "each entry says why it is left out" (some #(string/includes? % "Git ignores it") reasons) reasons)
    (check! "an ignored folder opens to list what it holds" (some? inside) inside)
    (check! "a file chosen there comes into the cloud, its box checked"
            (and (some #(string/includes? % "notes.md") chosen) lit)
            {:chosen chosen :lit lit})))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night" :commands "demo"})
           _ (harness/still! page)]
     (p/do (page-menu page)
           (sky-commands page)
           (chord page)
           (hiding page)
           (folder-menu page)
           (ignored page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (previews chromium)))))
