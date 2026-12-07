(ns codecloud.presentation.agents
  "Following the agents at work in the code, and the pins they leave."
  (:require [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.navigation :as navigation]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.shown :as shown]))

(defn- take-presence
  "The state after the host said where agents work, with a notice for each
  change to a file open in the cloud and a flight when the followed agent
  moved."
  [state message]
  (let [before (:presence state)
        after (presence-state/received before message)
        [notices latest] (presence-state/change-notices (:agents after) (set (keys (:buffers state))) (:dirty-paths state)
                                                        (:noticed-through before))
        noticed (reduce with-notice
                        (assoc state :presence (assoc after :noticed-through latest))
                        (remove (set (:notices state)) notices))
        destination (when (= :working-tree (get-in state [:snapshot :id]))
                      (presence-state/followed-place before after (presence-state/page-index (:snapshot state)) (shown/visible-ids state)))]
    (if destination
      (let [[requested source-effect] (shown/request-sources noticed [(:namespace-id destination)])]
        (changed requested source-effect [:fly-to-line (assoc destination :framing :following)]))
      (unchanged noticed))))

(defn- follow-agent
  "Follows agent `agent-id` with the camera until the person moves it,
  flying to where the agent works now, framed as following, or, for an
  agent yet to read anything, once it does."
  [state agent-id]
  (let [following (update state :presence #(assoc % :following agent-id :awaiting nil))]
    (if-let [place (:place (presence-state/agent-named (:presence state) agent-id))]
      (update (navigation/show-place following place) :effects
              (fn [effects]
                (mapv (fn [[kind payload :as effect]]
                        (if (= :fly-to-line kind)
                          [kind (cond-> (assoc payload :framing :following) (:whole? place) (assoc :whole? true))]
                          effect))
                      effects)))
      (unchanged following))))

(defn- with-overdue-check
  "The outcome of `state`, which may have begun waiting for an agent,
  checking a while later whether one connected."
  [state]
  (let [;; Claude Code connects within a second or two of starting, so
        ;; twenty seconds without an agent means none will come.
        patience-milliseconds 20000]
    (if-let [number (get-in state [:presence :awaiting :number])]
      (changed state [:later {:milliseconds patience-milliseconds :event [:awaiting-overdue number]}])
      (unchanged state))))

(defn- follow-an-agent
  "Follows the agent that connected last, or, with none connected, waits
  to follow the next to connect."
  [state]
  (if-let [newest (first (presence-state/connected-agents (:presence state)))]
    (follow-agent state (:id newest))
    (with-overdue-check (update state :presence presence-state/awaiting nil))))

(defn- toggle-following
  "Stops following an agent, or waiting for one, or else follows an agent
  as follow-an-agent does."
  [state]
  (let [{:keys [following awaiting]} (:presence state)]
    (if (or following awaiting)
      (unchanged (update state :presence presence-state/stopped))
      (follow-an-agent state))))

(defn- take-agent-launch
  "Follows the agent a command just started in a terminal once it
  connects, or at once when it connected already."
  [state {agent-name :agent :keys [at]}]
  (with-overdue-check (update state :presence presence-state/launched agent-name at)))

(defn- note-overdue-wait
  "Marks wait `number` as overdue when the cloud still waits for an
  agent then, so the chip says no agent connected."
  [state number]
  (if (= number (get-in state [:presence :awaiting :number]))
    (unchanged (assoc-in state [:presence :awaiting :overdue?] true))
    (unchanged state)))

(defn- dismiss-pin [state pin-id]
  (changed (update-in state [:presence :pins] (fn [pins] (filterv #(not= pin-id (:id %)) pins)))
           (send-effect :view/dismiss-pin {:pin-id pin-id})))

(def handlers
  {:connect-agent (fn [state] (changed state (send-effect :view/connect-agent {})))
   :agents-reporting (fn [state level]
                       (changed (assoc-in state [:agents :reporting] level)
                                (send-effect :view/agents-reporting {:level level})))
   :agents-wavescope-bands (fn [state bands]
                             (changed (assoc-in state [:agents :wavescope-bands] bands)
                                      (send-effect :view/agents-wavescope-bands {:bands bands})))
   :follow-agent follow-agent
   :follow-an-agent follow-an-agent
   :toggle-following toggle-following
   :awaiting-overdue note-overdue-wait
   :stop-following (quietly (fn [state] (update state :presence presence-state/stopped)))
   :show-agent (fn [state agent-id]
                 (navigation/show-place state (:place (presence-state/agent-named (:presence state) agent-id))))
   :show-pin (fn [state pin-id]
               (navigation/show-place state (some #(when (= pin-id (:id %)) %) (get-in state [:presence :pins]))))
   :dismiss-pin dismiss-pin})

(def message-handlers
  {:host/agents (quietly (fn [state message]
                           (assoc state :agents (select-keys message [:serving? :url :agents :problem :reporting :wavescope-bands]))))
   :host/presence take-presence
   :host/agent-launched take-agent-launch
   :host/follow-an-agent (fn [state _message] (follow-an-agent state))})
