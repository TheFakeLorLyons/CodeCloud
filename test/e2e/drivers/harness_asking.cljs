(ns harness-asking
  "Asking the host by intent, on files with and without an adapter."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def main-path "src/app/Main.kt")
(def greeter-path "src/app/Greeter.kt")

(defn- answering [page]
  (p/let [definitions (wait/until #(p/let [found (harness/state-at page [:snapshot :namespaces greeter-path :definitions])]
                                     (when (seq found) (set (map :name found))))
                                  15000)
          tokens (wait/until #(p/let [found (harness/state-at page [:editor-answers :semantic-tokens main-path :value])]
                                (when (seq found) found))
                             15000)]
    (check! "the host's symbols become a Kotlin page's definitions" (= #{"Greeter" "greet"} definitions) definitions)
    (check! "and its semantic tokens arrive to color the page" (some? tokens))))

(def nimbus-path "src/app/greeting.nimbus")

(defn- editor-language [page]
  (p/let [_ (harness/dispatch! page [:toggle-pane :views])
          label (wait/until #(dom/text page ".visibility-section li:has(input[data-language='nimbus'])") 5000)
          _ (harness/dispatch! page [:toggle-pane :views])
          _ (harness/lift-page! page nimbus-path "greeting")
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
    (check! "and the editor's symbols reach it, as they reach a Kotlin page" (= #{"Greeting"} definitions) definitions)))

(defn- hovering [page]
  (p/let [_ (harness/lift-page! page main-path "Main")
          [x y] (harness/point-of page main-path main-path 5 10)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          hover (wait/until #(p/let [shown (dom/present? page ".hud-editor-hover.is-shown")
                                     text (dom/text page ".hud-editor-hover")]
                               (when (and shown (string/includes? (str text) "println")) text))
                            5000)
          handlers (dom/count-of page ".hud-editor-hover [onerror], .hud-editor-hover script")
          _ (.up (.-keyboard page) "Control")
          closed (wait/until #(p/let [shown (dom/present? page ".hud-editor-hover.is-shown")] (not shown)) 5000)]
    (check! "holding the inspect key over a name the cloud does not define shows the host's hover" (some? hover) hover)
    (check! "rebuilt without the handlers it held" (= 0 handlers) handlers)
    (check! "letting the key go closes the hover" closed)))

(defn- jumping [page]
  (p/let [point (harness/point-of page main-path main-path 4 24)
          _ (harness/click-holding! page point ["Control"])
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          greeter (harness/screen-of page greeter-path)
          asked (harness/asked page)]
    (check! "Ctrl+click flies where the host says the name is defined"
            (and greeter (harness/near-center? greeter) (some #{:definition} asked))
            {:screen greeter :asked asked})))

(defn- listing-uses [page]
  (p/let [_ (harness/lift-page! page main-path "Main")
          point (harness/point-of page main-path main-path 5 25)
          _ (harness/click-holding! page point ["Control" "Shift"])
          menu (wait/until #(p/let [kind (harness/state-at page [:menu :kind])
                                    choices (harness/state-at page [:menu :choices])]
                              (when (= :references kind) (set (map :path choices))))
                           5000)
          _ (.press (.-keyboard page) "Escape")]
    (check! "Ctrl+Shift+click offers the places the host says use the name" (= #{main-path greeter-path} menu) menu)))

(def lantern-path "src/app/lantern.py")
(def welcome-path "src/app/welcome.py")

(defn- jump-from-welcome!
  "Resolves to the path and line it went to, and how many definitions were
  asked for."
  [page line column]
  (p/let [_ (harness/lift-page! page welcome-path "welcome")
          jumps-before (harness/state-at page [:jump-trail :jumps])
          [x y :as point] (harness/point-of page welcome-path welcome-path line column)
          ;; Ctrl asks about the name that the pointer rests on.
          _ (.move (.-mouse page) x y)
          _ (harness/drawn! page)
          asked-before (harness/asked page)
          _ (harness/click-holding! page point ["Control"])
          jump (wait/until #(p/let [jumps (harness/state-at page [:jump-trail :jumps])]
                              (when (> (count jumps) (count jumps-before)) (:to (last jumps))))
                           5000)
          _ (harness/still! page)
          asked-after (harness/asked page)]
    {:place (select-keys jump [:path :line])
     :asked (count (filter #{:definition} (drop (count asked-before) asked-after)))}))

(defn- adapter-page
  "A Python page, which has both an adapter and an extension here."
  [page]
  (p/let [imported (jump-from-welcome! page 5 12)
          through-value (jump-from-welcome! page 4 13)
          _ (harness/lift-page! page welcome-path "welcome")
          [x y] (harness/point-of page welcome-path welcome-path 4 6)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          hover (wait/until #(p/let [shown (dom/present? page ".hud-editor-hover.is-shown")] (when shown (dom/text page ".hud-editor-hover")))
                            5000)
          _ (.up (.-keyboard page) "Control")
          point (harness/point-of page welcome-path welcome-path 5 12)
          _ (harness/click-holding! page point ["Control" "Shift"])
          uses (wait/until #(p/let [kind (harness/state-at page [:menu :kind])
                                    choices (harness/state-at page [:menu :choices])]
                              (when (= :references kind) (set (map :path choices))))
                           5000)
          _ (.press (.-keyboard page) "Escape")]
    (check! "on a Python page an imported name flies to its definition with nothing asked"
            (= {:place {:path lantern-path :line 1} :asked 0} imported) imported)
    (check! "a method on a value flies where the host says" (and (= {:path lantern-path :line 2} (:place through-value)) (pos? (:asked through-value)))
            through-value)
    (check! "a local shows the host's hover" (string/includes? (str hover) "lantern,") hover)
    (check! "and Ctrl+Shift+click offers the uses the host gives" (= #{welcome-path lantern-path} uses) uses)))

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
  (p/let [_ (harness/dispatch! page [:toggle-pane :views])
          row (wait/until #(dom/present? page ".visibility-section input[data-language='markdown']") 5000)
          shown-before (harness/state-at page [:visible-ids])
          _ (dom/click! page ".visibility-section input[data-language='markdown']")
          hidden (wait/until #(p/let [shown (harness/state-at page [:visible-ids])]
                                (when-not (contains? shown "README.md") shown))
                             5000)
          _ (harness/dispatch! page [:toggle-pane :views])]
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
           (adapter-page page)
           (tabs page)
           (file-types page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
