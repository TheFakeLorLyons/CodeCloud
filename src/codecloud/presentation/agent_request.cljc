(ns codecloud.presentation.agent-request
  "Asking an agent for something: a connected one, one in a shell tab that
  isn't, or the model chosen from a provider."
  (:require [clojure.set :as set]
            [clojure.string :as string]
            [codecloud.agents.presence :as agent-presence]
            [codecloud.agents.roster :as roster]
            [codecloud.presentation.handling :refer [changed send-effect unchanged with-notice]]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.repl-state :as repl-state]))

(defn unconnected-agents
  "Those running in a shell tab here that the hub doesn't know, the last
  first. They go by a tour's files."
  [{:keys [presence] :as state}]
  (for [[tab agent-name] (reverse (presence-state/unconnected presence))
        :when (:terminal? (repl-state/session state tab))]
    {:id [:started tab] :name agent-name :initials (agent-presence/initials agent-name) :tab tab :connection :none}))

(defn unconnected? [agent]
  (= :none (:connection agent)))

(defn ask-label [agent]
  (if (unconnected? agent) "Ask it" "Ask a connected agent"))

(defn agents
  "Those that can be asked, the one that connected last first. The model
  can't give a tour without the hub's tools."
  [{:keys [presence agents] {:keys [model]} :assistant :as state}]
  (cond-> (into (vec (remove roster/assistant? (presence-state/connected-agents presence))) (unconnected-agents state))
    (and model (:serving? agents)) (conj {:id :model :name model :initials (agent-presence/initials model)
                                          :client roster/assistant-client :connection :connected})))

(defn at-hand
  "The one chosen in the Tours pane, or else the one followed, or the first."
  [{:keys [presence tours] :as state}]
  (let [listed (agents state)
        with-id (fn [id] (some #(when (= id (:id %)) %) listed))]
    (or (with-id (:chosen-agent tours)) (with-id (:following presence)) (first listed))))

(defn one-line
  "A line break would send the request from an agent's prompt, and a
  control character, as in a file's name, would act on the shell."
  [text]
  (string/replace (string/trim text) #"[\s\u0000-\u001f\u007f-\u009f]+" " "))

(defn shell-of
  "The tab of the agent's shell, when CodeCloud shows it."
  [{:keys [presence] :as state} agent]
  (when-let [tab (or (:tab agent) (get (set/map-invert (:tab-agents presence)) (:id agent)))]
    (when (:terminal? (repl-state/session state tab)) tab)))

(defn with-shell
  "Over the board, during a tour."
  [state]
  (cond-> (assoc-in state [:repl :open?] true)
    (:tour state) (assoc-in [:tour :shell?] true)))

(defn connect
  "Offers the ways to connect an agent, among them the one running in a
  shell tab here. `prompt` is the first message of one started from there."
  [state prompt]
  (let [{agent-name :name :keys [tab]} (first (unconnected-agents state))]
    (changed state (send-effect :view/connect-agent (cond-> {}
                                                      prompt (assoc :prompt prompt)
                                                      tab (assoc :running {:agent agent-name :tab tab}))))))

(defn connect-running
  "As far as CodeCloud can: the person sends the last command, so the
  agent's shell shows."
  [state agent-id]
  (if-let [{agent-name :name :keys [tab]} (some #(when (= agent-id (:id %)) %) (unconnected-agents state))]
    (update (repl-state/show-tab (with-shell state) tab) :effects
            conj (send-effect :view/connect-running {:agent agent-name :tab tab}))
    (unchanged state)))

(defn ask
  "An agent in a shell here gets `text` in its prompt, for the person to
  send. One elsewhere can't be reached, so they paste it there. Without an
  agent they are offered the ways to connect one, and Claude Code started
  that way has `text` as its first message. A model asked `afresh?` begins a
  new conversation."
  [state agent {:keys [text] :as request}]
  (let [tab (shell-of state agent)]
    (cond
      (nil? agent) (connect state text)
      (roster/assistant? agent) (changed state (send-effect :view/assistant-ask request))
      tab (update (repl-state/show-tab (with-shell state) tab) :effects conj [:paste-in-terminal {:tab tab :text text}])
      :else (changed (with-notice state (str "Copied what to ask. " (roster/agent-words (:name agent)) " runs outside CodeCloud, so paste it there."))
                     (send-effect :view/copy {:text text})))))
