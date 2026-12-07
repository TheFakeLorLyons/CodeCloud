(ns harness-asking
  "Asking the host by intent, the harness answering as language features and
  grammars would, on Java files, a language the host learned, a README, and
  VS Code's tabs."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def main-path "src/app/Main.java")
(def greeter-path "src/app/Greeter.java")

(defn- answering [page]
  (p/let [definitions (wait/until #(p/let [found (harness/state-at page [:snapshot :namespaces greeter-path :definitions])]
                                     (when (seq found) (set (map :name found))))
                                  15000)
          tokens (wait/until #(p/let [found (harness/state-at page [:editor-answers :semantic-tokens main-path :value])]
                                (when (seq found) found))
                             15000)]
    (check! "the host's symbols become a Java page's definitions" (= #{"Greeter" "greet"} definitions) definitions)
    (check! "and its semantic tokens arrive to color the page" (some? tokens))))

(def nimbus-path "src/app/greeting.nimbus")

(defn- editor-language [page]
  (p/let [_ (harness/dispatch! page [:toggle-views-panel])
          label (wait/until #(dom/text page ".visibility-section li:has(input[data-language='nimbus'])") 5000)
          _ (harness/dispatch! page [:toggle-views-panel])
          _ (harness/fly-to! page nimbus-path "greeting")
          marks (wait/until #(p/let [found (harness/state-at page [:editor-answers :syntax-tokens nimbus-path :value])]
                               (when (seq found) found))
                            15000)
          definitions (wait/until #(p/let [found (harness/state-at page [:snapshot :namespaces nimbus-path :definitions])]
                                     (when (seq found) (set (map :name found))))
                                  15000)]
    (check! "a file in a language the host learned is listed by that language's name" (string/includes? (str label) "Nimbus")
            label)
    (check! "the grammar's tokens arrive to color its comment, string, and number"
            (= #{:comment :string :number} (set (map #(nth % 3) marks)))
            marks)
    (check! "and the editor's symbols reach it, as they reach a Java page" (= #{"Greeting"} definitions) definitions)))

(defn- hovering [page]
  (p/let [_ (harness/fly-to! page main-path "Main")
          [x y] (harness/point-of page main-path main-path 5 10)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          hover (wait/until #(p/let [shown (dom/present? page ".hud-editor-hover.is-shown")
                                     text (dom/text page ".hud-editor-hover")]
                               (when (and shown (string/includes? (str text) "System")) text))
                            5000)
          handlers (dom/count-of page ".hud-editor-hover [onerror], .hud-editor-hover script")
          _ (.up (.-keyboard page) "Control")
          closed (wait/until #(p/let [shown (dom/present? page ".hud-editor-hover.is-shown")] (not shown)) 5000)]
    (check! "holding the inspect key over a name the cloud does not define shows the host's hover" (some? hover) hover)
    (check! "rebuilt without the handlers it held" (= 0 handlers) handlers)
    (check! "letting the key go closes the hover" closed)))

(defn- jumping [page]
  (p/let [point (harness/point-of page main-path main-path 4 10)
          _ (harness/click-holding! page point ["Control"])
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          greeter (harness/screen-of page greeter-path)
          asked (harness/asked page)]
    (check! "Ctrl+click flies where the host says the name is defined"
            (and greeter (harness/near-center? greeter) (some #{:definition} asked))
            {:screen greeter :asked asked})))

(defn- listing-uses [page]
  (p/let [_ (harness/fly-to! page main-path "Main")
          point (harness/point-of page main-path main-path 5 37)
          _ (harness/click-holding! page point ["Control" "Shift"])
          menu (wait/until #(p/let [kind (harness/state-at page [:menu :kind])
                                    choices (harness/state-at page [:menu :choices])]
                              (when (= :references kind) (set (map :path choices))))
                           5000)
          _ (.press (.-keyboard page) "Escape")]
    (check! "Ctrl+Shift+click offers the places the host says use the name" (= #{main-path greeter-path} menu) menu)))

(defn- tabs [page]
  (p/let [_ (harness/dispatch! page [:toggle-windows-menu])
          labels (wait/until #(p/let [found (dom/texts page ".windows-menu-tabs .windows-menu-item")]
                                (when (= 4 (count found)) found))
                             5000)
          _ (dom/click! page (str ".windows-menu-tabs .windows-menu-item[data-path='" greeter-path "']"))
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          greeter (harness/screen-of page greeter-path)
          _ (harness/dispatch! page [:toggle-windows-menu])
          _ (dom/click! page ".windows-menu-tabs .windows-menu-item[data-path='guide.md']")
          window (wait/until #(p/let [windows (harness/state-at page [:windows])]
                                (some (fn [window] (when (= "guide.md" (:source window)) window)) windows))
                             5000)
          _ (harness/dispatch! page [:toggle-windows-menu])
          _ (dom/click! page ".windows-menu-tabs .windows-menu-item[data-path^='/']")
          revealed (wait/until #(p/let [types (harness/sent page)] (some #{:view/reveal-tab} types)) 5000)]
    (check! "the windows menu lists VS Code's tabs" (= 4 (count labels)) labels)
    (check! "a tab showing a file the cloud holds flies to its page" (and greeter (harness/near-center? greeter)) greeter)
    (check! "a tab a window can show opens in a window" (some? window))
    (check! "any other tab shows in VS Code" (some? revealed))))

(defn- file-types [page]
  (p/let [_ (harness/dispatch! page [:toggle-views-panel])
          row (wait/until #(dom/present? page ".visibility-section input[data-language='markdown']") 5000)
          shown-before (harness/state-at page [:visible-ids])
          _ (dom/click! page ".visibility-section input[data-language='markdown']")
          hidden (wait/until #(p/let [shown (harness/state-at page [:visible-ids])]
                                (when-not (contains? shown "README.md") shown))
                             5000)
          _ (harness/dispatch! page [:toggle-views-panel])]
    (check! "the README is listed under File types" (and row (contains? shown-before "README.md")))
    (check! "and its box hides it" (some? hidden))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "features" :sky "night"})
           _ (harness/still! page)]
     (p/do (answering page)
           (editor-language page)
           (hovering page)
           (jumping page)
           (listing-uses page)
           (tabs page)
           (file-types page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
