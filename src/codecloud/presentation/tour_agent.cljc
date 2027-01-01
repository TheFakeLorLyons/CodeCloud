(ns codecloud.presentation.tour-agent
  "Who hears what is typed on a tour's cards, and asking an agent for a
  tour. A connected agent is on a tour once it gave it, answered on it, or
  asked how it stands. Any other shows only by what it writes in the tour's
  file."
  (:require [clojure.string :as string]
            [codecloud.agents.roster :as roster]
            [codecloud.counting :refer [some-of]]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.agent-request :as agent-request]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.shown :as shown]))

(defn- same-name? [one other]
  (let [[one other] (map string/lower-case [one other])]
    (or (string/starts-with? one other) (string/starts-with? other one))))

(defn- answering-by-file
  "The agent known here that goes by the tour's file: the one with the name
  written there, or when there is none, the only one."
  [{{:keys [giver]} :tour :as state}]
  (let [[candidate & more :as candidates] (remove roster/assistant? (agent-request/agents state))]
    (if giver
      (some #(when (same-name? giver (:name %)) %) candidates)
      (when-not more candidate))))

(defn listener
  "{:agent :on-tour?}: the agent on the tour, or else the one to ask. One
  that only shows by the tour's file is :by-file?, without an :agent when
  CodeCloud doesn't know it. nil when there is none."
  [{:keys [tour presence] :as state} now]
  (let [found (presence-state/agent-on-tour (presence-state/listed-agents presence) (:path tour))
        other (agent-request/at-hand state)]
    (cond
      (and found (not= :disconnected (presence-state/agent-status found now))) {:agent found :on-tour? true}
      (:by-file? tour) {:agent (answering-by-file state) :by-file? true}
      other {:agent other}
      found {:agent found :on-tour? true})))

(defn- waiting?
  "Whether anything typed on the tour's cards has no answer yet."
  [{{:keys [cards replies answers]} :tour}]
  (boolean (some (fn [{:keys [title]}] (seq (tour/unanswered (get replies title) (get-in answers [title :said])))) cards)))

(defn standing
  "{:agent :words :ask :connect? :shell}: how the agent stands, the label of
  the button that asks it, whether it can be connected, and the tab of its
  shell. [:tour :said-at] is when the person last typed something, or asked
  one, and :asked-at when they asked. An agent that doesn't listen only
  hears when asked."
  [{:keys [tour assistant] {:keys [awaiting]} :presence :as state} now]
  (let [patience-milliseconds 20000
        {:keys [on-tour? by-file? agent]} (listener state now)
        named (roster/agent-words (or (:name agent) (:giver tour)))
        status (when agent (presence-state/agent-status agent now))
        running? (and (roster/assistant? agent) (:running? assistant))
        at-work? (or (= :working status) running?)
        unconnected? (agent-request/unconnected? agent)
        listens? (or (roster/assistant? agent) (:listens? agent))
        told-at (if (or by-file? listens?) (:said-at tour) (:asked-at tour))
        just-told? (< (- now (or told-at 0)) patience-milliseconds)
        ask-to-listen "Ask it to listen"
        told (fn [words & [ask]]
               {:agent agent :words words :ask ask :connect? unconnected? :shell (agent-request/shell-of state agent)})]
    (cond
      (and (:agent awaiting) (not (:overdue? awaiting)) (not on-tour?) (or (:running? awaiting) (not by-file?)))
      (assoc (told (str (roster/agent-words (:agent awaiting)) (if (:running? awaiting) " is connecting" " is starting")))
             :agent nil :connect? false :shell (:tab awaiting))

      (and by-file? (waiting? state) (not just-told?)) (told (str named " hasn't answered yet") (if agent "Ask again" "Connect an agent"))
      by-file? (told (str named " answers through the tour's file")
                     (cond
                       (nil? agent) "Connect an agent"
                       (not unconnected?) (agent-request/ask-label agent)))

      ;; An agent that isn't connected can still read what was typed.
      (nil? agent) (told (if (or (:giver tour) (seq (:replies tour))) "Answers come through the tour's file" "No agent is connected")
                         "Connect an agent")
      (= :disconnected status) (told (str named " has left") "Connect an agent")
      (= :reconnecting status) (told (str named " is reconnecting"))
      (and on-tour? listens? (not running?) (not (waiting? state))) (told (str named " waits for you"))
      (and on-tour? at-work?) (told (str named " is at work") (when-not listens? ask-to-listen))
      just-told? (told (str named " hears of it"))
      (not on-tour?) (told (str named " isn't on this tour yet") (agent-request/ask-label agent))
      listens? (told (str named " hasn't answered yet") "Ask again")
      :else (told (str named " isn't listening") ask-to-listen))))

;; What to ask

(defn- request [{:keys [settings]} & sentences]
  (string/join " " (concat (map agent-request/one-line sentences)
                           [(str "The tool tour_guide says how"
                                 (when-let [guide (:tour-guide settings)] (str ", and so does the file " guide)) ".")])))

(defn- request-to-join [{:keys [tour] :as state}]
  (request state
           (str "Give me the tour " (:path tour) " in CodeCloud from here on.")
           "See where I am with tour_view and listen true, answer what I typed on its cards, and then wait for what I do next."))

(defn- request-for-tour [state wish]
  (let [wish (string/trim wish)]
    (request state (str "Give me a tour in CodeCloud: " wish (when-not (re-find #"[.!?]$" wish) ".")))))

;; Asking

(defn wish-for-page
  "What the Tours pane starts out with for a page, or for the lines
  selected on it."
  [{:keys [snapshot] :as state} page-id]
  (let [{[first-line last-line :as selected] :lines :keys [path]} (shown/selected-lines state page-id)]
    (cond
      (nil? selected) (str "Explain " (page/primary-path (get-in snapshot [:namespaces page-id])))
      (= first-line last-line) (str "Explain line " first-line " of " path)
      :else (str "Explain lines " first-line " to " last-line " of " path))))

(defn wish-for-folder [path]
  (if (string/blank? path) "Explain how this codebase fits together" (str "Explain the code in " path)))

(defn told-on-cards
  "The effect by which a model of one's own hears what the person `did`,
  when it gives the tour. Other agents hear of it through the answers file."
  [{:keys [tour presence]} titles did]
  (let [{:keys [connection] :as agent} (presence-state/agent-on-tour (presence-state/listed-agents presence) (:path tour))
        most-named 5]
    (when (and agent (roster/assistant? agent) (not= :disconnected connection))
      (send-effect :view/assistant-ask {:text (str "On the " (if (next titles) "cards " "card ")
                                                   (some-of (map #(str "“" % "”") titles) most-named)
                                                   " of the tour " (:path tour) ", I " did)}))))

(defn told-of-pick [state titles picked]
  (told-on-cards state titles (str "picked " (if (keyword? picked) (name picked) (str "“" picked "”")) ".")))

(defn- ask-on-tour [state now]
  (let [{:keys [agent]} (listener state now)
        left? (= :disconnected (presence-state/agent-status agent now))]
    (agent-request/ask (update state :tour assoc :said-at now :asked-at now) (when-not left? agent) {:text (request-to-join state)})))

(defn- ask-for-tour [state wish]
  (if (string/blank? wish)
    (unchanged state)
    (agent-request/ask state (agent-request/at-hand state) {:text (request-for-tour state wish) :afresh? true})))

(def handlers
  {:ask-on-tour ask-on-tour
   :ask-for-tour ask-for-tour
   :choose-agent (quietly (fn [state agent-id] (assoc-in state [:tours :chosen-agent] agent-id)))
   :copy-tour-request (fn [state wish]
                        (changed (with-notice state "Copied what to ask. Paste it to any agent that works in this folder.")
                                 (send-effect :view/copy {:text (request-for-tour state wish)})))
   :wish-for-tour (fn [state wish] (changed (panes/opened state :tours) [:begin-wish wish]))
   :toggle-shell-on-tour (fn [state tab]
                           (if (and (get-in state [:tour :shell?]) (get-in state [:repl :open?]))
                             (unchanged (assoc-in state [:tour :shell?] false))
                             (repl-state/show-tab (agent-request/with-shell state) tab)))})
