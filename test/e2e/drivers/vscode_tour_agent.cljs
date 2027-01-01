(ns vscode-tour-agent
  "An agent gives a tour through the hub: it writes the slides, waits for
  the person as its guide says, answers, and changes code once it may."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private util-path "src/demo/util.cljc")

(def ^:private tour-path "tours/rounding.tour.edn")

(def ^:private answers-path "tours/rounding.answers.edn")

(defn- renaming [title new-name]
  {:title title :kind "bug" :say "The name says too little."
   :change [{:file util-path :old "(defn round-to [" :new (str "(defn " new-name " [")}]})

(defn- cards! [session & cards]
  (agent/call-tool! session "tour_cards" {:tour tour-path :title "Rounding" :cards cards}))

(defn- on-disk? [folder words]
  (string/includes? (fixtures/read-text folder util-path) words))

(defn- invited [frame session folder]
  (p/let [refused (cards! session (assoc-in (renaming "A name" "rounded") [:change 0 :old] "(defn no-such-thing ["))
          nothing (not (fs/existsSync (path/join folder tour-path)))
          written (cards! session {:title "How it rounds" :say "By a step." :code [{:file util-path :show ["round-to"]}]}
                          (renaming "A name" "rounded"))
          notice (dom/text-becomes! frame ".tour-invitation" "Rounding, 2 slides")
          _ (dom/click-text! frame ".tour-invitation button" "Start")
          _ (dom/click! frame ".overview-begin")
          offered (dom/text-becomes! frame ".talk-who .action-button" "Ask it to listen")
          _ (agent/call-tool! session "tour_view" {:listen true})
          waits (dom/text-becomes! frame ".talk-standing" "The agent (Claude Code) waits for you")]
    (check! "slides that don't fit the code are refused, with the reason" (and nothing (string/includes? refused "Nothing was written")) refused)
    (check! "a tour from an agent invites in its name" (string/includes? (str notice) "The agent (Claude Code) has a tour for you") [written notice])
    (check! "it is told not to wait, and the card offers to ask it" (and offered (string/includes? written "Don't wait for what they do on it")) [offered written])
    (check! "once told to listen, the card tells that it waits" (some? waits))))

(defn- wait-command
  "The command the tool says to wait with."
  [view]
  (some #(when (re-find #"^\s*(while|until) " %) (string/trim %)) (string/split-lines view)))

(defn- command-now [session]
  (p/let [view (agent/call-tool! session "tour_view" {})]
    (wait-command view)))

(defn- waited!
  "Resolves to whether the command outlasts `quiet!`, and ends once `act!`
  has run."
  [command quiet! act!]
  (let [^js running (child-process/spawn "sh" #js ["-c" command] #js {:stdio "ignore"})
        ended (atom false)]
    (.on running "exit" #(reset! ended true))
    (p/let [_ (quiet!)
            ;; The command looks once a second.
            _ (wait/pause 2500)
            sleeps? (or process/windows? (not @ended))
            _ (act!)
            ends? (or process/windows? (wait/until #(p/resolved @ended) 10000))]
      (.kill running)
      {:sleeps? sleeps? :ends? (and sleeps? (boolean ends?))})))

(defn- at-card? [frame title]
  (dom/text-becomes! frame ".board-card .card-title" title))

(defn- answered?
  "Whether the answers file comes to have the words, or to lack them."
  [folder words has?]
  (wait/until #(p/resolved (and (fs/existsSync (path/join folder answers-path))
                                (= has? (string/includes? (fixtures/read-text folder answers-path) words))))
              10000))

(defn- with-misfit [tour-text]
  (let [end (string/last-index-of tour-text "]")]
    (str (subs tour-text 0 end)
         "\n  {:title \"Misfit\" :change [{:file \"" util-path "\" :old \"(defn gone [\" :new \"x\"}]}"
         (subs tour-text end))))

(defn- mistaken!
  "The agent writes a card that doesn't fit, sees what is wrong with it, and
  takes it out."
  [folder]
  (let [tour-text (fixtures/read-text folder tour-path)]
    (p/let [_ (fixtures/write! folder tour-path (with-misfit tour-text))
            told (answered? folder ":problems" true)
            _ (fixtures/write! folder tour-path tour-text)
            mended (answered? folder ":problems" false)]
      (check! "the agent reads of its own mistake in the answers file" (and told mended) [told mended]))))

(defn- accepted! [page frame folder]
  (p/let [_ (dom/press! page "ArrowRight")
          _ (at-card? frame "A name")
          _ (dom/click-text! frame ".card-choices .choice" "Accept")]
    (answered? folder ":picked :accept" true)))

(defn- reverted!
  "The agent puts the old code back in the file, once leaving the slide has
  saved the new."
  [page frame folder]
  (p/let [;; VS Code notes a file's time just after it has saved it, and would
          ;; take what is written before that for its own.
          save-milliseconds 1500
          _ (dom/press! page "ArrowLeft")
          _ (at-card? frame "How it rounds")
          saved (wait/until #(p/resolved (on-disk? folder "(defn rounded [")) 10000)
          _ (wait/pause save-milliseconds)
          _ (fixtures/write! folder util-path (string/replace (fixtures/read-text folder util-path) "(defn rounded [" "(defn round-to ["))
          open-again (answered? folder ":picked" false)]
    (check! "a change that the agent takes back leaves its card open again" (and saved open-again) [saved open-again])))

(defn- undone! [page frame]
  (p/do (dom/click-text! frame ".card-choices .choice" "Undo")
        (dom/text-becomes! frame ".card-choices .choice" "Accept")
        (dom/press! page "ArrowLeft")
        (at-card? frame "How it rounds")))

(defn- say! [page frame text]
  (p/do (dom/click! frame ".hud-board .compose-input")
        (.type (.-keyboard page) text #js {:delay 10})
        (.press (.-keyboard page) "Enter")))

(defn- seen-on-first-slide
  "What tour_view tells. The cloud reports the slide once a second."
  [session]
  (wait/until #(p/let [text (agent/call-tool! session "tour_view" {})]
                 (when (string/includes? text "The person is on slide 1") text))
              5000))

(defn- talked [page frame session folder]
  (p/let [nothing! #(p/resolved nil)
          view (seen-on-first-slide session)
          command (wait-command (str view))
          clicked (waited! command #(mistaken! folder) #(accepted! page frame folder))
          for-again (command-now session)
          clicked-again (waited! for-again #(reverted! page frame folder) #(accepted! page frame folder))
          for-undo (command-now session)
          taken-back (waited! for-undo nothing! #(undone! page frame))
          for-words (p/let [seen (seen-on-first-slide session)] (wait-command (str seen)))
          typed (waited! for-words nothing! #(say! page frame "Who calls it?"))
          heard (seen-on-first-slide session)
          again (wait-command (str heard))
          _ (agent/call-tool! session "tour_answer" {:text "Only `demo.core`."})
          answer (dom/text-becomes! frame ".card-talk .said-by-agent" "Only demo.core.")
          waits (dom/text-becomes! frame ".talk-standing" "The agent (Claude Code) waits for you")]
    (check! "the agent sees the slide the person is on, with its code"
            (and (string/includes? (str view) "slide 1, “How it rounds”") (string/includes? (str view) "(defn round-to [")) view)
    (check! "its command to wait with ends once a button is clicked, and not by its own mistake" (:ends? clicked) [command clicked])
    (check! "nor by taking the change back itself, only by the next click" (:ends? clicked-again) [for-again clicked-again])
    (check! "the next one once the click is taken back" (:ends? taken-back) [for-undo taken-back])
    (check! "and the one after once something is typed" (:ends? typed) [for-words typed])
    (check! "then it reads what was typed" (string/includes? (str heard) "They: Who calls it?") heard)
    (check! "and waits for the next with another command" (= 5 (count (disj (set [command for-again for-undo for-words again]) nil)))
            [command for-again for-undo for-words again])
    (check! "its answer shows on the card" (and answer waits) [answer waits])))

(defn- proposed [page frame session folder]
  (p/let [_ (cards! session (renaming "Another name" "round-by"))
          added (dom/text-becomes! frame ".card-number" "1 / 3")
          _ (dom/click! frame ".card-overview")
          standing (dom/texts frame ".small-slide .standing")
          _ (dom/click! frame ".agent-writes input")
          _ (wait/pause 500)
          command (command-now session)
          made (atom {})
          woken (waited! command
                         (fn []
                           (p/let [_ (cards! session (renaming "Another name" "round-with") (assoc (renaming "An idea" "round-as") :kind "sketch"))
                                   told (dom/text-becomes! frame ".hud-notices .notice" "The agent made a change: “Another name”")
                                   accepted (wait/until #(p/let [found (dom/texts frame ".small-slide .standing")]
                                                           (= ["" "Open" "Accepted" "Open"] (vec found)))
                                                        10000)]
                             (reset! made {:told told :accepted accepted :unsaved (not (on-disk? folder "round-with"))})))
                         (fn []
                           (p/do (dom/click! frame ".overview-begin")
                                 (at-card? frame "How it rounds")
                                 (say! page frame "Thanks."))))
          {:keys [told accepted unsaved]} @made
          saved (wait/until #(p/resolved (on-disk? folder "(defn round-with [")) 10000)
          view (agent/call-tool! session "tour_view" {})]
    (check! "slides the agent adds raise the number, and turn no page" (some? added) added)
    (check! "a change it proposes waits at first" (= ["" "Open" "Open"] (vec standing)) standing)
    (check! "let to write, its next one is made at once, but no sketch is" (and told accepted) [told accepted])
    (check! "and saved on going to another slide" (and unsaved saved) [unsaved saved])
    (check! "which doesn't wake the agent, as the person's next word does" (:ends? woken) [command woken])
    (check! "the agent is told that it may write" (string/includes? view "They let you write") view)))

(defn- always-listening [{:keys [page settings-file]} frame]
  (p/let [kept? (fn [] (string/includes? (fs/readFileSync settings-file "utf8") "\"codecloud.agents.listenOnTours\": true"))
          before? (kept?)
          _ (dom/click! frame ".card-overview")
          _ (dom/click! frame ".always-listen input")
          after? (wait/until #(p/resolved (kept?)) 10000)
          _ (dom/click! frame ".always-listen input")
          _ (wait/until #(p/resolved (not (kept?))) 10000)
          _ (dom/click! frame ".overview-begin")
          _ (at-card? frame "How it rounds")]
    (check! "whether agents always listen is kept as a setting" (and (not before?) after?) [before? after?])))

(defn- misfit-written
  "Into the file by hand, since the tool would refuse it."
  [frame folder]
  (p/let [_ (fixtures/write! folder tour-path (with-misfit (fixtures/read-text folder tour-path)))
          told (dom/text-becomes! frame ".hud-notices .notice" "“(defn gone [” isn't in")
          notices (dom/texts frame ".hud-notices .notice")]
    (check! "a change that can't be made isn't told as one that was"
            (and told (not-any? #(string/includes? % "“Misfit”") notices)) (vec notices))))

(defn- changed-outside [frame folder]
  (p/let [_ (fixtures/write! folder util-path (str (fixtures/read-text folder util-path) "\n(defn halve [value]\n  (/ value 2))\n"))
          told (dom/text-becomes! frame ".hud-notices .notice" "by itself, outside the tour")]
    (check! "a change it makes with its own tools is told as one from outside the tour" (some? told) told)))

(defn- asked-in [page frame session]
  (p/let [_ (agent/close! session)
          left (dom/text-becomes! frame ".talk-standing" "The agent (Claude Code) has left")
          _ (dom/click-text! frame ".talk-who .action-button" "Connect an agent")
          _ (vscode/pick-choice! page "Claude Code here")
          asked (wait/until #(p/let [rows (dom/texts frame ".hud-repl .xterm-rows")]
                               (some (fn [text] (when (string/includes? (string/replace text #"\s+" " ") "It was asked: Give me the tour") text)) rows))
                            40000)
          isnt-yet (dom/text-becomes! frame ".talk-standing" "Claude Code")]
    (check! "once it is gone, the card says so" (some? left) left)
    (check! "and Claude Code can be started with what to do as its first message" (some? asked) [asked isnt-yet])))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           editor (vscode/launch! folder settings options)
           page (:page editor)
           frame (vscode/enter-cloud! page)
           session (vscode/connect-stand-in! editor config-file)]
     (p/do (invited frame session folder)
           (talked page frame session folder)
           (proposed page frame session folder)
           (always-listening editor frame)
           (misfit-written frame folder)
           (changed-outside frame folder)
           (asked-in page frame session)))))
