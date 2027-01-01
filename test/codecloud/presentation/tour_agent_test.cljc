(ns codecloud.presentation.tour-agent-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is]]
            [codecloud.agents.roster :as roster]
            [codecloud.presentation.agent-request :as agent-request]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.tour-agent :as tour-agent]
            [codecloud.presentation.ui-state :as ui-state]))

(def ^:private now 1000000)

(def ^:private claude
  {:id "s1" :name "Claude Code" :connection :connected :calls 3 :since 5 :active-at (- now 300000)})

(def ^:private codex
  {:id "s2" :name "Codex" :connection :connected :calls 3 :since 9 :active-at (- now 300000)})

(def ^:private model
  {:id "s3" :name "test-model" :client roster/assistant-client :connection :connected :calls 1 :since 2 :active-at (- now 300000)})

(defn- on-tour [agent] (assoc agent :tour "a.tour.edn" :listens? true))

(defn- not-listening [agent] (assoc (on-tour agent) :listens? false))

(defn- state-with [& agents]
  {:presence {:agents (vec agents)}
   :tour {:path "a.tour.edn" :cards [{:title "One"}] :replies {} :answers {}}})

(defn- with-model [state]
  (assoc state :agents {:serving? true} :assistant {:model "test-model"}))

(defn- standing [state]
  (let [{:keys [agent words ask]} (tour-agent/standing state now)]
    (cond-> [(:id agent) words] ask (conj ask))))

(def ^:private how-to "The tool tour_guide says how, and so does the file /ext/tours/README.md.")

(defn- asked
  "[effects state] of asking on a tour, or in the pane."
  [state event]
  (let [{:keys [effects] asked-state :state} (ui-state/handle (-> (merge ui-state/initial-state state)
                                                                  (assoc-in [:settings :tour-guide] "/ext/tours/README.md"))
                                                              event)]
    [(mapv (fn [[kind payload]] (if (= :send kind) (dissoc payload :protocol/version) [kind payload])) effects) asked-state]))

(def ^:private join-request
  (str "Give me the tour a.tour.edn in CodeCloud from here on. See where I am with tour_view and listen true, answer what I typed on its cards, "
       "and then wait for what I do next. " how-to))

(deftest the-card-tells-who-hears-it
  (is (= [nil "No agent is connected" "Connect an agent"] (standing (state-with))))
  (is (= [nil "Answers come through the tour's file" "Connect an agent"] (standing (assoc-in (state-with) [:tour :replies "One"] ["Because."])))
      "an agent answers that isn't connected")
  (is (= [:model "The agent (test-model) isn't on this tour yet" "Ask a connected agent"] (standing (with-model (state-with)))))
  (is (= ["s2" "The agent (Codex) isn't on this tour yet" "Ask a connected agent"] (standing (state-with codex)) (standing (state-with claude codex)))
      "of several, the one that connected last")
  (is (= "s1" (first (standing (assoc-in (state-with claude codex) [:presence :following] "s1")))) "unless another is followed")
  (is (= ["s1" "The agent (Claude Code) waits for you"]
         (standing (state-with (on-tour claude))) (standing (assoc-in (state-with codex (on-tour claude)) [:presence :following] "s2"))))
  (is (= ["s1" "The agent (Claude Code) is reconnecting"] (standing (state-with (on-tour (assoc claude :connection :reconnecting))))))
  (let [gone (on-tour (assoc claude :connection :disconnected))]
    (is (= ["s1" "The agent (Claude Code) has left" "Connect an agent"] (standing (state-with gone))))
    (is (= ["s2" "The agent (Codex) isn't on this tour yet" "Ask a connected agent"] (standing (state-with gone codex))) "and another could take over")
    (is (= [:view/connect-agent] (map :type (first (asked (state-with gone) [:ask-on-tour now])))) "one that has left isn't asked")))

(deftest the-card-tells-whether-an-answer-comes
  (let [asked (fn [agent said-at]
                (-> (state-with (on-tour agent))
                    (assoc-in [:tour :answers "One" :said] [{:text "Why?" :after 0}])
                    (assoc-in [:tour :said-at] said-at)))
        words (comp second standing)]
    (is (= "The agent (Claude Code) hears of it" (words (asked claude (- now 500)))))
    (is (= "The agent (Claude Code) is at work" (words (asked (assoc claude :active-at (- now 100)) (- now 30000)))))
    (is (= ["s1" "The agent (Claude Code) hasn't answered yet" "Ask again"] (standing (asked claude (- now 30000)))
           (standing (update (asked claude nil) :tour dissoc :said-at)))
        "also when it was typed the last time the tour was open")
    (is (= "The agent (Claude Code) waits for you" (words (assoc-in (asked claude (- now 500)) [:tour :replies "One"] ["Because."]))))))

(deftest the-card-tells-when-nobody-listens
  (let [state (state-with (not-listening claude))
        typed (-> state
                  (assoc-in [:tour :answers "One" :said] [{:text "Why?" :after 0}])
                  (assoc-in [:tour :said-at] (- now 500)))]
    (is (= ["s1" "The agent (Claude Code) isn't listening" "Ask it to listen"] (standing state) (standing typed))
        "also right after something was typed")
    (is (= ["s1" "The agent (Claude Code) is at work" "Ask it to listen"] (standing (state-with (not-listening (assoc claude :active-at (- now 100)))))))
    (let [[effects asked-state] (asked typed [:ask-on-tour now])]
      (is (= [{:type :view/copy :text join-request}] effects))
      (is (= "The agent (Claude Code) hears of it" (second (standing asked-state)))))
    (is (= "The agent (test-model) waits for you" (second (standing (state-with (not-listening model))))) "a model of one's own always hears")))

;; Asking

(deftest without-an-agent-one-is-connected-first
  (let [[effects state] (asked (state-with) [:ask-on-tour now])]
    (is (= [{:type :view/connect-agent :prompt join-request}] effects))
    (let [[effects state] (asked state [:host {:type :host/start-agent :prompt join-request}])]
      (is (= [{:type :view/shell-open :tab "tab-1" :start-agent? true :prompt join-request}] effects) "Claude Code starts with what was asked")
      (is (= [true true] [(get-in state [:tour :shell?]) (get-in state [:repl :open?])]) "its shell shows, as it may ask something first")
      (is (= false (get-in (second (asked state [:toggle-shell-on-tour "tab-1"])) [:tour :shell?])))
      (let [starting (assoc-in state [:presence :awaiting] {:agent "Claude Code" :tab "tab-1"})]
        (is (= [nil "The agent (Claude Code) is starting"] (standing starting)))
        (is (= "tab-1" (:shell (tour-agent/standing starting now))))
        (is (= ["s1" "The agent (Claude Code) hears of it"] (standing (assoc-in state [:presence :agents] [claude]))) "it was told, and has yet to look")))))

(deftest a-file-name-cannot-act-on-the-shell
  (let [[[connecting]] (asked (assoc-in (state-with) [:tour :path] "a\u0015b\u001b\r\nc.tour.edn") [:ask-on-tour now])]
    (is (string/starts-with? (:prompt connecting) "Give me the tour a b c.tour.edn in CodeCloud"))))

(deftest a-connected-agent-is-asked-where-it-runs
  (let [here (-> (state-with claude)
                 (assoc-in [:presence :tab-agents] {"tab-1" "s1"})
                 (assoc :repl (-> (:repl ui-state/initial-state)
                                  (assoc :tabs ["tab-1"])
                                  (assoc-in [:sessions "tab-1"] {:kind :shell :terminal? true}))))
        [effects state] (asked here [:ask-on-tour now])]
    (is (= [[:paste-in-terminal {:tab "tab-1" :text join-request}]] effects) "in its prompt, for the person to send")
    (is (= ["tab-1" true] [(get-in state [:repl :active]) (get-in state [:tour :shell?])]))
    (is (= "tab-1" (:shell (tour-agent/standing here now)))))
  (let [[effects state] (asked (state-with claude) [:ask-on-tour now])]
    (is (= [{:type :view/copy :text join-request}] effects))
    (is (= ["Copied what to ask. The agent (Claude Code) runs outside CodeCloud, so paste it there."] (:notices state)))))

;; Agents that aren't connected

(defn- in-shell
  "`agent-name` runs in the shell tab, and hasn't reached the hub."
  [state agent-name]
  (-> state
      (assoc-in [:presence :started] {"tab-1" agent-name})
      (assoc :repl (-> (:repl ui-state/initial-state)
                       (assoc :tabs ["tab-1"])
                       (assoc-in [:sessions "tab-1"] {:kind :shell :terminal? true})))))

(deftest an-agent-in-a-shell-here-is-seen-without-a-connection
  (let [here (in-shell (state-with) "Claude Code")
        standing-keys (fn [state] (select-keys (tour-agent/standing state now) [:words :ask :connect? :shell]))]
    (is (= {:words "The agent (Claude Code) isn't on this tour yet" :ask "Ask it" :connect? true :shell "tab-1"} (standing-keys here)))
    (is (= [[:paste-in-terminal {:tab "tab-1" :text join-request}]] (first (asked here [:ask-on-tour now]))) "it is asked as any other")
    (is (= "s1" (:id (agent-request/at-hand (in-shell (state-with claude) "Codex")))) "a connected one comes first")
    (is (= "No agent is connected" (:words (standing-keys (assoc-in here [:repl :sessions] {})))) "its tab has closed")
    (let [answering (assoc-in here [:tour :by-file?] true)]
      (is (= {:words "The agent (Claude Code) answers through the tour's file" :ask nil :connect? true :shell "tab-1"} (standing-keys answering)))
      (is (= "The agent (Claude Code) answers through the tour's file" (:words (standing-keys (assoc-in answering [:tour :giver] "claude")))))
      (is (= ["The agent (Claude Code) hasn't answered yet" "Ask again"]
             ((juxt :words :ask) (standing-keys (assoc-in answering [:tour :answers "One" :said] [{:text "Why?" :after 0}])))))
      (is (= {:words "The agent (Codex) answers through the tour's file" :ask "Connect an agent" :connect? false :shell nil}
             (standing-keys (assoc-in answering [:tour :giver] "Codex")))
          "another agent than the one in the shell, from outside")
      (let [quitting (second (asked answering [:host {:type :host/agent-ended :tab "tab-1"}]))]
        (is (= "No agent is connected" (:words (standing-keys quitting))))
        (is (= "The agent (Codex) answers through the tour's file"
               (:words (standing-keys (second (asked (assoc-in answering [:tour :giver] "Codex") [:host {:type :host/agent-ended :tab "tab-1"}])))))
            "the one outside goes on")))))

(deftest an-agent-that-runs-is-connected-from-its-shell
  (let [here (assoc-in (in-shell (state-with) "Claude Code") [:tour :by-file?] true)
        [effects state] (asked here [:connect-running [:started "tab-1"]])]
    (is (= [{:type :view/connect-running :agent "Claude Code" :tab "tab-1"}] effects))
    (is (= ["tab-1" true] [(get-in state [:repl :active]) (get-in state [:tour :shell?])]) "its shell shows")
    (let [[effects waiting] (asked state [:host {:type :host/hub-command :agent "Claude Code" :tab "tab-1" :text "/reload-plugins" :at now}])
          newcomer (assoc claude :since (+ now 900))
          connected (second (asked waiting [:host {:type :host/presence :agents [newcomer] :pins []}]))]
      (is (= [:paste-in-terminal {:tab "tab-1" :text "/reload-plugins"}] (last effects)) "for the person to send")
      (is (= [nil "The agent (Claude Code) is connecting"] (standing waiting)))
      (is (= ["s1" "The agent (Claude Code) answers through the tour's file" "Ask a connected agent"] (standing connected)))
      (is (= "tab-1" (:shell (tour-agent/standing connected now))))
      (let [quitting (second (asked waiting [:host {:type :host/agent-ended :tab "tab-1"}]))]
        (is (= [1 0 0] (map (comp count :notices) [waiting connected quitting])) "what to press is told until it has connected, or quit")))
    (is (= [[] []] [(first (asked here [:connect-running [:started "tab-9"]]))
                    (first (asked here [:host {:type :host/hub-command :agent "Claude Code" :tab "tab-9" :text "/reload-plugins" :at now}]))])
        "a tab that has closed takes nothing")
    (is (= [{:type :view/connect-agent :running {:agent "Claude Code" :tab "tab-1"}}] (first (asked here [:connect-agent])))
        "the ways to connect an agent begin with it")))

(deftest a-model-hears-of-what-is-typed-on-its-tour
  (let [typing (fn [state] (asked (assoc-in state [:tour :slide] 1) [:say-on-card " Why? " now]))
        sent-types (fn [state] (map :type (first (typing state))))
        [[_said told] state] (typing (state-with (on-tour model)))]
    (is (= {:type :view/assistant-ask :text "On the card “One” of the tour a.tour.edn, I typed: Why?"} told))
    (is (= "The agent (test-model) is at work" (second (standing (assoc-in state [:assistant :running?] true)))))
    (is (= [:view/say] (sent-types (state-with (on-tour claude) model)) (sent-types (state-with model)) (sent-types (state-with)))
        "and of no other tour's")))

(deftest a-model-hears-of-every-click-too
  (let [told (fn [agent event]
               (some #(when (= :view/assistant-ask (:type %)) (:text %))
                     (first (asked (assoc-in (state-with agent) [:tour :slide] 1) event))))]
    (is (= "On the card “One” of the tour a.tour.edn, I picked reject." (told (on-tour model) [:pick ["One"] :reject])))
    (is (= "On the card “One” of the tour a.tour.edn, I picked “Later”." (told (on-tour model) [:pick ["One"] "Later"])))
    (is (= "On the cards “One”, “Two” of the tour a.tour.edn, I took back what I had picked." (told (on-tour model) [:undo-picks ["One" "Two"]])))
    (is (= ["The agent (test-model) is at work" "The agent (test-model) waits for you"]
           (for [running? [true false]]
             (second (standing (assoc-in (state-with (on-tour model)) [:assistant :running?] running?)))))
        "on what they picked, though nothing they typed waits for an answer")
    (is (nil? (told (on-tour claude) [:pick ["One"] :reject])) "other agents hear of it through the answers file")
    (is (nil? (told model [:pick ["One"] :reject])))))

(deftest a-tour-is-asked-for-in-the-pane
  (let [prompt (fn [wish] (-> (asked {} [:ask-for-tour wish]) first first :prompt))]
    (is (= (str "Give me a tour in CodeCloud: review how saving works. " how-to)
           (prompt "review how\n  saving works ")))
    (is (string/starts-with? (prompt "Why does it fail?") "Give me a tour in CodeCloud: Why does it fail? The tool")))
  (is (= [] (first (asked {} [:ask-for-tour " "]))))
  (is (= [[:view/assistant-ask true]] (map (juxt :type :afresh?) (first (asked (with-model (state-with)) [:ask-for-tour "Saving"]))))
      "a model isn't sent the last tour's conversation again"))

(deftest the-pane-tells-whom-to-ask
  (let [state (with-model (state-with claude codex model))
        choosing (fn [state agent-id] (:id (agent-request/at-hand (second (asked state [:choose-agent agent-id])))))]
    (is (= ["Codex" "Claude Code" "test-model"] (map :name (agent-request/agents state))) "a model once, connected or not")
    (is (= ["Codex" "Claude Code"] (map :name (agent-request/agents (assoc state :agents {:serving? false}))))
        "and only while it can reach the hub's tools")
    (is (= "s2" (:id (agent-request/at-hand state))))
    (is (= ["s1" :model] (map (partial choosing state) ["s1" :model])))
    (is (= "s2" (choosing state "s9")) "one that has left is no choice")
    (let [choosing-a-model (second (asked state [:assistant-model]))
          told (fn [state model-name] (:id (agent-request/at-hand (second (asked state [:host {:type :host/assistant :model model-name}])))))]
      (is (= :model (told choosing-a-model "another-model")) "who chooses a model means to ask it")
      (is (= "s2" (:id (agent-request/at-hand choosing-a-model)) (told choosing-a-model "test-model")) "who closes the list again does not")
      (is (= "s2" (told (dissoc state :assistant) "test-model")) "nor who opens a cloud with one chosen before"))))

(deftest a-wish-names-what-was-clicked
  (let [state {:snapshot {:namespaces {"app.save" {:files [{:path "src/app/save.clj"}]}}}
               :editing {:namespace-id "app.save" :path "src/app/save.clj"}}
        selecting (fn [caret anchor] (assoc state :buffers {"src/app/save.clj" {:caret caret :anchor anchor}}))]
    (is (= "Explain src/app/save.clj" (tour-agent/wish-for-page state "app.save")
           (tour-agent/wish-for-page (selecting [3 1] [3 1]) "app.save")))
    (is (= "Explain lines 4 to 12 of src/app/save.clj" (tour-agent/wish-for-page (selecting [3 1] [11 2]) "app.save")
           (tour-agent/wish-for-page (selecting [11 2] [3 1]) "app.save")
           ;; Only the start of line 13 is reached.
           (tour-agent/wish-for-page (selecting [3 1] [12 0]) "app.save")))
    (is (= "Explain line 4 of src/app/save.clj" (tour-agent/wish-for-page (selecting [3 1] [3 9]) "app.save")))
    (is (= "Explain the code in src/app" (tour-agent/wish-for-folder "src/app")))
    (is (= "Explain how this codebase fits together" (tour-agent/wish-for-folder "")))
    (let [{:keys [state effects]} (ui-state/handle ui-state/initial-state [:wish-for-tour "Explain it"])]
      (is (= [true [[:begin-wish "Explain it"]]] [(panes/open? state :tours) effects])))))
