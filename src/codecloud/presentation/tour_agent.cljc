(ns codecloud.presentation.tour-agent
  "Who hears what is typed on a tour's cards, and asking an agent for a
  tour. An agent is on a tour once it gave it, answered on it, or asked how
  it stands."
  (:require [clojure.string :as string]
            [codecloud.agents.roster :as roster]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.agent-request :as agent-request]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.shown :as shown]))

(defn listener
  "{:agent :on-tour?}: the agent on the tour, or else the one to ask. nil
  when none is connected."
  [{:keys [tour presence] :as state} now]
  (let [found (presence-state/agent-on-tour (presence-state/listed-agents presence) (:path tour))
        other (agent-request/at-hand state)]
    (cond
      (and found (not= :disconnected (presence-state/agent-status found now))) {:agent found :on-tour? true}
      other {:agent other}
      found {:agent found :on-tour? true})))

(defn- waiting?
  "Whether anything typed on the tour's cards has no answer yet."
  [{{:keys [cards replies answers]} :tour}]
  (boolean (some (fn [{:keys [title]}] (seq (tour/unanswered (get replies title) (get-in answers [title :said])))) cards)))

(defn standing
  "{:agent :words :ask :shell}: how the agent stands, the label of the
  button that asks it, and the tab of its shell. [:tour :said-at] is when the
  person last typed something, or asked one."
  [{:keys [tour assistant] {:keys [awaiting]} :presence :as state} now]
  (let [patience-milliseconds 20000
        {:keys [on-tour?] {agent-name :name :as agent} :agent} (listener state now)
        status (when agent (presence-state/agent-status agent now))
        at-work? (or (= :working status) (and (roster/assistant? agent) (:running? assistant)))
        just-told? (< (- now (:said-at tour 0)) patience-milliseconds)
        told (fn [words & [ask]] {:agent agent :words words :ask ask :shell (agent-request/shell-of state agent)})]
    (cond
      (and (:agent awaiting) (not (:overdue? awaiting)) (not on-tour?))
      (assoc (told (str (:agent awaiting) " is starting")) :agent nil :shell (:tab awaiting))

      ;; An agent that isn't connected can still read what was typed.
      (nil? agent) (told (if (seq (:replies tour)) "Answers come through the tour's file" "No agent is connected") "Connect an agent")
      (= :disconnected status) (told (str agent-name " has left") "Connect an agent")
      (= :reconnecting status) (told (str agent-name " is reconnecting"))
      (and on-tour? (not (waiting? state))) (told (str agent-name " waits for you"))
      (and on-tour? at-work?) (told (str agent-name " is at work"))
      just-told? (told (str agent-name " hears of it"))
      (not on-tour?) (told (str agent-name " isn't on this tour yet") agent-request/ask-label)
      :else (told (str agent-name " hasn't answered yet") "Ask again"))))

;; What to ask

(defn- request [{:keys [settings]} & sentences]
  (string/join " " (concat (map agent-request/one-line sentences)
                           [(str "The tool tour_guide says how"
                                 (when-let [guide (:tour-guide settings)] (str ", and so does the file " guide)) ".")])))

(defn- request-to-join [{:keys [tour] :as state}]
  (request state
           (str "Give me the tour " (:path tour) " in CodeCloud from here on.")
           "See where I am with tour_view, answer what I typed on its cards, and then wait for what I do next."))

(defn- request-for-tour [state wish]
  (let [wish (string/trim wish)]
    (request state (str "Give me a tour in CodeCloud: " wish (when-not (re-find #"[.!?]$" wish) ".")) "Then wait for what I do on it.")))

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

(defn told-on-card
  "The effect by which a model hears of what was typed, when it gives the
  tour. Other agents hear of it through the answers file."
  [{:keys [tour] :as state} title text now]
  (let [{:keys [agent on-tour?]} (listener state now)]
    (when (and on-tour? (roster/assistant? agent))
      (send-effect :view/assistant-ask {:text (str "On the card “" title "” of the tour " (:path tour) ", I typed: " text)}))))

(defn- ask-on-tour [state now]
  (let [{:keys [agent]} (listener state now)
        left? (= :disconnected (presence-state/agent-status agent now))]
    (agent-request/ask (assoc-in state [:tour :said-at] now) (when-not left? agent) {:text (request-to-join state)})))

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
