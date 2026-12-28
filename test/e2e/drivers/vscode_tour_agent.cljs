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
          waits (dom/text-becomes! frame ".talk-standing" "Claude Code waits for you")]
    (check! "slides that don't fit the code are refused, with the reason" (and nothing (string/includes? refused "Nothing was written")) refused)
    (check! "a tour from an agent invites in its name" (string/includes? (str notice) "Claude Code has a tour for you") [written notice])
    (check! "and the card tells that it waits" (some? waits))))

(defn- wait-command
  "The command the tool says to wait with."
  [view]
  (some #(when (re-find #"^\s*(while|until) " %) (string/trim %)) (string/split-lines view)))

(defn- ends!
  "Resolves to whether the command ends, once `act!` has run."
  [command act!]
  (let [^js running (child-process/spawn "sh" #js ["-c" command] #js {:stdio "ignore"})
        ended (atom false)]
    (.on running "exit" #(reset! ended true))
    (p/let [_ (wait/pause 1500)
            early @ended
            _ (act!)
            in-time (wait/until #(p/resolved @ended) 10000)]
      (.kill running)
      (and (not early) (boolean in-time)))))

(defn- say! [page frame text]
  (p/do (dom/click! frame ".hud-board .compose-input")
        (.type (.-keyboard page) text #js {:delay 10})
        (.press (.-keyboard page) "Enter")))

(defn- talked [page frame session]
  (p/let [;; The cloud reports the slide once a second.
          view (wait/until #(p/let [text (agent/call-tool! session "tour_view" {})]
                              (when (string/includes? text "The person is on slide 1") text))
                           5000)
          command (wait-command (str view))
          woken (if process/windows? (p/do (say! page frame "Who calls it?") true) (ends! command #(say! page frame "Who calls it?")))
          heard (agent/call-tool! session "tour_view" {})
          again (wait-command heard)
          _ (agent/call-tool! session "tour_answer" {:text "Only `demo.core`."})
          answer (dom/text-becomes! frame ".card-talk .said-by-agent" "Only demo.core.")
          waits (dom/text-becomes! frame ".talk-standing" "Claude Code waits for you")]
    (check! "the agent sees the slide the person is on, with its code"
            (and (string/includes? (str view) "slide 1, “How it rounds”") (string/includes? (str view) "(defn round-to [")) view)
    (check! "its command to wait with ends once something is typed" woken command)
    (check! "then it reads what was typed" (string/includes? heard "They: Who calls it?") heard)
    (check! "and waits for the next with another command" (and again (not= command again)) again)
    (check! "its answer shows on the card" (and answer waits) [answer waits])))

(defn- proposed [frame session folder]
  (p/let [_ (cards! session (renaming "Another name" "round-by"))
          added (dom/text-becomes! frame ".card-number" "1 / 3")
          _ (dom/click! frame ".card-overview")
          standing (dom/texts frame ".small-slide .standing")
          _ (dom/click! frame ".agent-writes input")
          _ (wait/pause 500)
          _ (cards! session (renaming "Another name" "round-with") (assoc (renaming "An idea" "round-as") :kind "sketch"))
          told (dom/text-becomes! frame ".hud-notices .notice" "The agent made a change: “Another name”")
          accepted (wait/until #(p/let [found (dom/texts frame ".small-slide .standing")] (= ["" "Open" "Accepted" "Open"] (vec found))) 10000)
          unsaved (not (on-disk? folder "round-with"))
          _ (dom/click! frame ".overview-begin")
          saved (wait/until #(p/resolved (on-disk? folder "(defn round-with [")) 10000)
          view (agent/call-tool! session "tour_view" {})]
    (check! "slides the agent adds raise the number, and turn no page" (some? added) added)
    (check! "a change it proposes waits at first" (= ["" "Open" "Open"] (vec standing)) standing)
    (check! "let to write, its next one is made at once, but no sketch is" (and told accepted) [told accepted])
    (check! "and saved on going to another slide" (and unsaved saved) [unsaved saved])
    (check! "the agent is told that it may write" (string/includes? view "They let you write") view)))

(defn- misfit-written
  "Into the file by hand, since the tool would refuse it."
  [frame folder]
  (let [tour-text (fixtures/read-text folder tour-path)
        end (string/last-index-of tour-text "]")]
    (p/let [_ (fixtures/write! folder tour-path (str (subs tour-text 0 end)
                                                     "\n  {:title \"Misfit\" :change [{:file \"" util-path "\" :old \"(defn gone [\" :new \"x\"}]}"
                                                     (subs tour-text end)))
            told (dom/text-becomes! frame ".hud-notices .notice" "“(defn gone [” isn't in")
            notices (dom/texts frame ".hud-notices .notice")]
      (check! "a change that can't be made isn't told as one that was"
              (and told (not-any? #(string/includes? % "“Misfit”") notices)) (vec notices)))))

(defn- changed-outside [frame folder]
  (p/let [_ (fixtures/write! folder util-path (str (fixtures/read-text folder util-path) "\n(defn halve [value]\n  (/ value 2))\n"))
          told (dom/text-becomes! frame ".hud-notices .notice" "by itself, outside the tour")]
    (check! "a change it makes with its own tools is told as one from outside the tour" (some? told) told)))

(defn- asked-in [page frame session]
  (p/let [_ (agent/close! session)
          left (dom/text-becomes! frame ".talk-standing" "Claude Code has left")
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
           (talked page frame session)
           (proposed frame session folder)
           (misfit-written frame folder)
           (changed-outside frame folder)
           (asked-in page frame session)))))
