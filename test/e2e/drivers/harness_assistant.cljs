(ns harness-assistant
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- opening [page]
  (p/let [_ (.press (.-keyboard page) "q")
          opened (harness/state-becomes! page [:assistant :open?] true?)
          focused (wait/until #(dom/focused? page "assistant-input") 10000)
          model (dom/text page ".hud-assistant .assistant-model-name")]
    (check! "Q opens the assistant's pane" (true? opened))
    (check! "with the keys in its box" focused)
    (check! "the pane names its model" (string/includes? (str model) "stand-in") model)))

(defn- asking [page]
  (p/let [_ (.type (.-keyboard page) "Where does planting start?" #js {:delay 10})
          _ (.press (.-keyboard page) "Enter")
          question (wait/until #(p/let [text (dom/text page ".hud-assistant .assistant-question")]
                                  (when (string/includes? (str text) "planting") text))
                               10000)
          answered (wait/until #(p/let [running (harness/state-at page [:assistant :running?])
                                        answers (dom/count-of page ".hud-assistant .assistant-answer")
                                        streaming (dom/count-of page ".hud-assistant .assistant-answer.is-streaming")]
                                  (and (false? running) (pos? answers) (zero? streaming)))
                               15000)
          tools (dom/texts page ".hud-assistant .assistant-tool-title")]
    (check! "Enter asks the question" (some? question))
    (check! "the answer reads the codebase through tools" (= 2 (count tools)) tools)
    (check! "the answer arrives and nothing streams once it has" answered)))

(defn- disclosing [page]
  (p/let [_ (.click (.last (.locator page ".hud-assistant .assistant-tool-toggle")))
          result (wait/until #(p/let [found (dom/texts page ".hud-assistant .assistant-tool-result:visible")]
                                (some (fn [text] (when (string/includes? text "defn plant") text)) found))
                             5000)]
    (check! "a tool's disclosure shows what it answered" (some? result))))

(defn- placing [page]
  (p/let [places (dom/count-of page ".hud-assistant .assistant-place")
          _ (.click (.first (.locator page ".hud-assistant .assistant-place")))
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          pane (dom/box page ".hud-assistant")
          landed (harness/screen-of page "orchard.core")]
    (check! "the answer names places in the code" (pos? places) places)
    (check! "a place flies to its line, clear of the pane"
            (and landed pane (< (+ (first landed) (nth landed 2)) (+ (:x pane) 40)))
            {:page landed :pane-left (:x pane)})))

(defn- closing-and-keeping [page]
  (p/let [entries (dom/count-of page ".hud-assistant .assistant-transcript > *")
          _ (dom/click! page ".hud-assistant .assistant-input")
          _ (.press (.-keyboard page) "Escape")
          left-box (wait/until #(p/let [focused (dom/focused? page "assistant-input")] (not focused)) 3000)
          _ (.press (.-keyboard page) "Escape")
          closed (harness/state-becomes! page [:assistant :open?] false?)
          _ (dom/click! page ".assistant-button")
          reopened (harness/state-becomes! page [:assistant :open?] true?)
          kept (dom/count-of page ".hud-assistant .assistant-transcript > *")
          _ (dom/click! page ".agents-button")
          coworkers (harness/state-becomes! page [:presence :pane-open?] true?)
          coworkers-box (dom/box page ".hud-coworkers")
          assistant-box (dom/box page ".hud-assistant")]
    (check! "Escape leaves the box first" left-box)
    (check! "and then closes the pane" (false? closed))
    (check! "the toolbar opens it again with the conversation kept" (and (true? reopened) (= entries kept)) [entries kept])
    (check! "the Coworkers pane opens above it in the dock"
            (and coworkers coworkers-box assistant-box (< (:y coworkers-box) (:y assistant-box)))
            {:coworkers coworkers-box :assistant assistant-box})))

(defn- starting-over [page]
  (p/let [_ (dom/click! page ".hud-assistant .assistant-new")
          cleared (wait/until #(p/let [found (dom/count-of page ".hud-assistant .assistant-question")] (zero? found)) 5000)]
    (check! "the new conversation button starts over" cleared)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (opening page)
           (asking page)
           (disclosing page)
           (placing page)
           (closing-and-keeping page)
           (starting-over page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
