(ns codecloud.presentation.agent-request
  "Asking an agent for something: a connected one, or the model chosen from
  a provider."
  (:require [clojure.set :as set]
            [clojure.string :as string]
            [codecloud.agents.presence :as agent-presence]
            [codecloud.agents.roster :as roster]
            [codecloud.presentation.handling :refer [changed send-effect with-notice]]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.repl-state :as repl-state]))

(def ask-label "Ask a connected agent")

(defn agents
  "Those that can be asked, the one that connected last first. The model
  can't give a tour without the hub's tools."
  [{:keys [presence agents] {:keys [model]} :assistant}]
  (cond-> (vec (remove roster/assistant? (presence-state/connected-agents presence)))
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
  (when-let [tab (get (set/map-invert (:tab-agents presence)) (:id agent))]
    (when (:terminal? (repl-state/session state tab)) tab)))

(defn with-shell
  "Over the board, during a tour."
  [state]
  (cond-> (assoc-in state [:repl :open?] true)
    (:tour state) (assoc-in [:tour :shell?] true)))

(defn ask
  "An agent in a shell here gets `text` in its prompt, for the person to
  send. One elsewhere can't be reached, so they paste it there. Without an
  agent they are offered the ways to connect one, and Claude Code started
  that way has `text` as its first message. A model asked `afresh?` begins a
  new conversation."
  [state agent {:keys [text] :as request}]
  (let [tab (shell-of state agent)]
    (cond
      (nil? agent) (changed state (send-effect :view/connect-agent {:prompt text}))
      (roster/assistant? agent) (changed state (send-effect :view/assistant-ask request))
      tab (update (repl-state/show-tab (with-shell state) tab) :effects conj [:paste-in-terminal {:tab tab :text text}])
      :else (changed (with-notice state (str "Copied what to ask. " (:name agent) " runs outside CodeCloud, so paste it there."))
                     (send-effect :view/copy {:text text})))))
