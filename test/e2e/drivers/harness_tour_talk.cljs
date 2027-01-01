(ns harness-tour-talk
  "Talking on a tour's cards, who hears it, asking an agent for a tour,
  sketches, and letting the agent write."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private tour-path "test/talk.tour.edn")

(def ^:private slug-change
  [{:file "src/orchard/util.clj" :old "(defn slug [x]" :new "(defn slug [text]"}])

(def ^:private cards
  [{:title "Slugs" :say "They keep their spaces." :change slug-change}
   {:title "An idea" :kind :sketch :say "Shorter ones." :change [{:file "src/orchard/util.clj" :old "(defn ratio [x]" :new "(defn ratio [y]"}]}
   {:title "Only words" :say "No code here."}])

(defn- give! [page message]
  (harness/deliver! page (merge {:type :host/tour :path tour-path :tour {:title "Talk" :cards cards} :answers {} :made {}} message)))

(def ^:private claude
  {:id "s1" :name "Claude Code" :client "claude-code" :initials "CC" :hue 235 :connection :connected :calls 3 :since 1 :active-at 1})

(def ^:private codex
  (assoc claude :id "s2" :name "Codex" :client "codex" :initials "CO" :since 2))

(defn- present! [page & agents]
  (harness/deliver! page {:type :host/presence :pins [] :agents (vec agents)}))

(defn- talking [page]
  (p/let [_ (give! page {})
          _ (harness/state-becomes! page [:tour :slide] #(= 0 %))
          _ (dom/press! page "ArrowRight")
          alone (dom/text-becomes! page ".talk-standing" "No agent is connected")
          _ (present! page (assoc claude :tour tour-path))
          deaf (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) isn't listening")
          ways (dom/texts page ".talk-who .action-button")
          _ (present! page (assoc claude :tour tour-path :listens? true))
          waits (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) waits for you")
          _ (dom/click! page ".hud-board .compose-input")
          ;; 1 is Accept, and the arrows turn slides, but not in the box.
          _ (dom/type! page "Why 1?")
          _ (dom/press! page "ArrowLeft")
          _ (dom/press! page "Shift+Enter")
          _ (dom/press! page "Enter")
          said (wait/until #(p/let [found (dom/text page ".card-talk .said-by-person")]
                              (when (re-matches #"Why 1\s+\?" (str found)) found))
                           8000)
          slide (harness/state-at page [:tour :slide])
          picked (harness/state-at page [:tour :answers "Slugs" :picked])
          hears (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) hears of it")
          sent (harness/sent page)]
    (check! "with no agent, the card says so" (some? alone))
    (check! "and tells that one on the tour doesn't listen, and how to ask it" (and deaf (= ["Ask it to listen"] (mapv string/trim ways))) [deaf ways])
    (check! "or that it waits" (some? waits))
    (check! "what is typed in the box shows in the conversation, and turns no slide and picks nothing"
            (and said (= 1 slide) (nil? picked)) [said slide picked])
    (check! "the agent hears of it" (and hears (some #{:view/say} sent)) [hears sent])))

(defn- answered [page]
  (let [said {"Slugs" {:said [{:text "Why 1\n?" :after 0}]}}
        with-replies (fn [& replies] {:tour {:title "Talk" :cards (assoc-in cards [0 :replies] (vec replies))} :answers said})]
    (p/let [_ (give! page (with-replies "Because **links** break."))
            answer (dom/text-becomes! page ".card-talk strong" "links")
            waits (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) waits for you")
            _ (dom/press! page "Escape")
            _ (dom/press! page "ArrowRight")
            _ (harness/state-becomes! page [:tour :slide] #(= 2 %))
            _ (give! page (with-replies "Because **links** break." "And more."))
            elsewhere (dom/text-becomes! page ".talk-answer" "New answer on “Slugs”")
            _ (dom/press! page "Home")
            marked (wait/until #(dom/visible? page ".small-slide:nth-child(1) .slide-answer") 5000)
            _ (dom/press! page "ArrowRight")
            read-there (harness/state-becomes! page [:tour :unread] empty?)]
      (check! "the answer shows under it, in Markdown" (and answer waits) [answer waits])
      (check! "an answer on another slide is told on the card, and marked on the first slide"
              (and elsewhere marked) [elsewhere marked])
      (check! "until that slide is seen" (some? read-there)))))

(defn- sketched-and-written [page]
  (p/let [_ (dom/press! page "Home")
          _ (harness/state-becomes! page [:tour :slide] #(= 0 %))
          sketch (dom/has-class? page ".small-slide:nth-child(2)" "is-sketch")
          choosable (dom/count-of page ".slide-choose")
          _ (dom/click! page ".agent-writes input")
          _ (harness/state-becomes! page [:tour :agent-writes?] true?)
          another {:title "Another" :change [{:file "src/orchard/util.clj" :old "(defn clamp [x]" :new "(defn clamp [n]"}]}
          _ (give! page {:tour {:title "Talk" :cards (conj cards another)}})
          sent (wait/until #(p/let [types (harness/sent page)] (some #{:view/pick} types)) 5000)
          still-on (harness/state-at page [:tour :agent-writes?])]
    (check! "a sketch looks like one, and isn't among those accepted at once" (and sketch (= 1 choosable)) [sketch choosable])
    (check! "let to write, the agent's new change is sent to be made at once" (and sent still-on) [sent still-on])))

(defn- always-listening [page]
  (p/let [_ (dom/press! page "Home")
          off-at-first (harness/state-at page [:agents :listen-on-tours?])
          _ (dom/click! page ".always-listen input")
          on (harness/state-becomes! page [:agents :listen-on-tours?] true?)
          asked (wait/until #(p/let [types (harness/sent page)] (some #{:view/listen-on-tours} types)) 5000)
          _ (dom/click! page ".always-listen input")
          off (harness/state-becomes! page [:agents :listen-on-tours?] false?)
          checked (wait/until #(p/let [found (dom/evaluate page "() => document.querySelector('.always-listen input').checked")] (not found)) 3000)]
    (check! "the first slide sets whether agents always listen" (and (false? off-at-first) on asked) [off-at-first on asked])
    (check! "and shows what is set" (and (false? off) checked))))

(defn- asked-on-the-tour [page]
  (p/let [_ (present! page)
          _ (dom/press! page "ArrowRight")
          _ (dom/text-becomes! page ".talk-standing" "No agent is connected")
          _ (dom/click-text! page ".talk-who .action-button" "Connect an agent")
          starting (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) is starting")
          shown (wait/until #(dom/visible? page ".hud-repl") 5000)
          _ (dom/click! page ".talk-shell")
          hidden (wait/until #(p/let [visible (dom/visible? page ".hud-repl")] (not visible)) 5000)]
    (check! "Connect an agent can start Claude Code, with its shell over the board" (and starting shown) [starting shown])
    (check! "and Shell hides that" hidden)))

(defn- connected-from-its-shell
  "Claude Code, started just before, runs on without having connected."
  [page]
  (let [labels (fn [] (dom/texts page ".talk-who .action-button"))
        in-order? (fn [expected found] (= expected (mapv string/trim found)))]
    (p/let [number (harness/state-at page [:presence :awaiting :number])
            ;; What the 20 seconds it is given would end with.
            _ (harness/dispatch! page [:awaiting-overdue number])
            ;; It was started with the request for the tour.
            seen (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) hears of it")
            ways (labels)
            _ (give! page {:tour {:title "Talk" :cards (assoc-in cards [0 :replies] ["Because links break."])}})
            answers (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) answers through the tour's file")
            answering-ways (labels)
            _ (dom/click-text! page ".talk-who .action-button" "Connect it")
            connecting (dom/text-becomes! page ".talk-standing" "The agent (Claude Code) is connecting")
            shown (wait/until #(dom/visible? page ".hud-repl") 5000)
            told (wait/until #(p/let [texts (dom/texts page ".hud-notices .notice")]
                                (some (fn [text] (string/includes? text "Press Enter in its shell")) texts))
                             5000)
            _ (dom/click! page ".talk-shell")
            _ (wait/until #(p/let [visible (dom/visible? page ".hud-repl")] (not visible)) 5000)]
      (check! "an agent in a shell tab that isn't connected is seen on the card, to connect"
              (and seen (in-order? ["Connect it" "Shell"] ways)) [seen ways])
      (check! "and that it answers, once the tour's file has an answer" (and answers (in-order? ["Connect it" "Shell"] answering-ways))
              [answers answering-ways])
      (check! "Connect it shows its shell and says what to press" (and connecting shown told) [connecting shown told]))))

(defn- asked-in-the-pane [page]
  (p/let [_ (dom/press! page "Escape")
          _ (wait/until #(dom/visible? page ".hud-toolbar") 5000)
          _ (harness/dispatch! page [:open-menu {:kind :folder :path "src/orchard" :x 300 :y 300}])
          _ (dom/click-text! page ".hud-menu .menu-item" "Ask for a tour of this")
          filled (wait/until #(p/let [value (dom/evaluate page "() => document.querySelector('.hud-tours .compose-input').value")]
                                (when (seq value) value))
                             5000)
          ;; Claude Code runs in the shell it was started in.
          _ (present! page claude)
          _ (harness/state-becomes! page [:presence :tab-agents] seq)
          _ (dom/click! page ".ask-agent")
          pasted (wait/until #(p/let [sent (harness/sent page)] (some #{:view/pty-input} sent)) 5000)
          _ (harness/dispatch! page [:wish-for-tour "Saving"])
          _ (present! page claude codex)
          followed (dom/text-becomes! page ".agent-choice.is-selected" "Claude Code")
          _ (dom/click-text! page ".agent-choice" "Codex")
          chosen (dom/text-becomes! page ".agent-choice.is-selected" "Codex")
          _ (dom/click! page ".ask-agent")
          told (wait/until #(p/let [texts (dom/texts page ".hud-notices .notice")]
                              (some (fn [text] (string/includes? text "runs outside CodeCloud, so paste it there")) texts))
                           5000)
          sent (harness/sent page)
          disabled (dom/evaluate page "() => document.querySelector('.ask-agent').disabled")]
    (check! "a folder's menu fills in what to ask for" (= "Explain the code in src/orchard" filled) filled)
    (check! "the request goes to the shell of an agent that runs in one" pasted)
    (check! "of several agents the one followed is asked, unless a click chooses another" (and followed chosen) [followed chosen])
    (check! "and for an agent elsewhere it is copied" (and told (some #{:view/copy} sent)) [told sent])
    (check! "and with nothing written there is nothing to ask" disabled)))

(defn- model-asked [page]
  (p/let [_ (dom/click-text! page ".agent-ways button" "Choose a model")
          chosen (dom/text-becomes! page ".agent-choice.is-selected" "stand-in")
          ask! (fn [wish]
                 (p/do (harness/dispatch! page [:wish-for-tour wish])
                       (dom/click! page ".hud-tours .compose-input")
                       (.press (.-keyboard page) "Enter")
                       (dom/text-becomes! page ".model-at-work" "The agent (stand-in) is at work")))
          at-work (ask! "Planting")
          said (dom/text-becomes! page ".model-said strong" "orchard.core")
          _ (ask! "An endless garden")
          _ (dom/click-text! page ".model-at-work button" "Stop")
          stopped (dom/text-becomes! page ".model-said" "Stopped.")]
    (check! "a model of one's own is chosen beside the agents" chosen)
    (check! "Enter asks it, and the pane tells what it says" (and at-work said) [at-work said])
    (check! "and stops it" stopped)))

(defn- asked-about-lines [page]
  (p/let [harvest-path "src/orchard/harvest.clj"
          _ (harness/dispatch! page [:toggle-pane :tours])
          _ (harness/lift-page! page "orchard.harvest" "harvest")
          [x y] (harness/point-of page "orchard.harvest" harvest-path 3 6)
          _ (.click (.-mouse page) x y)
          _ (harness/state-becomes! page [:editing :path] #(= harvest-path %))
          _ (dom/press! page "Shift+ArrowDown")
          _ (harness/state-becomes! page [:buffers harvest-path :caret] #(= 4 (first %)))
          _ (.click (.-mouse page) x y #js {:button "right"})
          _ (dom/click-text! page ".hud-menu .menu-item" "Ask for a tour of this")
          filled (wait/until #(p/let [value (dom/evaluate page "() => document.querySelector('.hud-tours .compose-input').value")]
                                (when (string/includes? value "lines") value))
                             5000)]
    (check! "with lines selected, a page's menu names them" (= "Explain lines 4 to 5 of src/orchard/harvest.clj" filled) filled)))

(defn- reopened
  "Another tour between, so that the card is drawn before the board shows."
  [page]
  (let [height-of-a-line 30
        left-on-its-card! (fn [path]
                            (p/do (give! page {:path path})
                                  (harness/state-becomes! page [:tour :path] #(= path %))
                                  (harness/dispatch! page [:go-to-slide 1])
                                  (wait/until #(dom/visible? page ".hud-board .compose-input") 5000)
                                  (harness/dispatch! page [:leave-tour])
                                  (wait/until #(p/let [visible (dom/visible? page ".hud-board")] (not visible)) 5000)))]
    (p/let [_ (left-on-its-card! tour-path)
            _ (left-on-its-card! "test/other.tour.edn")
            _ (give! page {})
            slide (harness/state-becomes! page [:tour :slide] some?)
            _ (wait/until #(dom/visible? page ".hud-board .compose-input") 5000)
            {:keys [height]} (dom/box page ".hud-board .compose-input")]
      (check! "a tour that goes on at its slide has the whole box to type in" (= [1 height-of-a-line] [slide height]) [slide height]))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:sky "day" :shells "terminal"})
           _ (harness/still! page)]
     (p/do (talking page)
           (answered page)
           (sketched-and-written page)
           (always-listening page)
           (asked-on-the-tour page)
           (connected-from-its-shell page)
           (asked-in-the-pane page)
           (model-asked page)
           (asked-about-lines page)
           (reopened page)
           (p/let [errors (harness/errors page)]
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
