(ns codecloud.presentation.agents
  "Following agents as they work, and the pins they leave."
  (:require [codecloud.model.tour :as tour]
            [codecloud.presentation.agent-request :as agent-request]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.navigation :as navigation]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.tour-state :as tour-state]))

(defn- take-presence
  "During a tour the cloud is out of sight, so nothing flies there."
  [state message]
  (let [before (:presence state)
        after (presence-state/received before message)
        [notices latest] (presence-state/change-notices (:agents after)
                                                        {:open-paths (set (keys (:buffers state)))
                                                         :dirty-paths (:dirty-paths state)
                                                         :tour-paths (set (tour/files-named (get-in state [:tour :cards])))}
                                                        (:noticed-through before))
        noticed (reduce with-notice
                        (assoc state :presence (assoc after :noticed-through latest))
                        (remove (set (:notices state)) notices))
        destination (when (and (= :working-tree (get-in state [:snapshot :id])) (not (tour-state/touring? state)))
                      (presence-state/followed-place before after (presence-state/page-index (:snapshot state)) (:visible-ids state)))]
    (if destination
      (let [[requested source-effect] (shown/request-sources noticed [(:namespace-id destination)])]
        (changed requested source-effect [:fly-to-line (assoc destination :framing :following)]))
      (unchanged noticed))))

(defn- follow-agent [state agent-id]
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
  "Checks a while later whether the agent waited for has connected."
  [state]
  (let [;; Claude Code connects within a second or two of starting.
        patience-milliseconds 20000]
    (if-let [number (get-in state [:presence :awaiting :number])]
      (changed state [:later {:milliseconds patience-milliseconds :event [:awaiting-overdue number]}])
      (unchanged state))))

(defn- follow-an-agent [state]
  (if-let [newest (first (presence-state/connected-agents (:presence state)))]
    (follow-agent state (:id newest))
    (with-overdue-check (update state :presence presence-state/awaiting nil))))

(defn- toggle-following [state]
  (let [{:keys [following awaiting]} (:presence state)]
    (if (or following awaiting)
      (unchanged (update state :presence presence-state/stopped))
      (follow-an-agent state))))

(defn- take-agent-launch
  "The agent may have connected already."
  [state {agent-name :agent :keys [at tab]}]
  (with-overdue-check (update state :presence presence-state/launched agent-name at tab)))

(defn- start-claude-code
  "Opens a shell only when no Claude Code is at work or starting. `prompt`,
  when given, is its first message."
  [state prompt]
  (let [{:keys [agent tab] :as at-work} (presence-state/at-work (:presence state) "Claude Code")
        shell-tab (when (repl-state/session state tab) tab)
        menu-closed (assoc-in state [:repl :menu-open?] false)
        shown-state (if shell-tab (:state (repl-state/show-tab menu-closed shell-tab)) menu-closed)]
    (cond
      (nil? at-work) (update (repl-state/new-shell-tab state nil {:prompt prompt}) :state agent-request/with-shell)
      (nil? agent) (changed shown-state)
      shell-tab (follow-agent shown-state (:id agent))
      :else (-> (follow-agent shown-state (:id agent))
                (update :state with-notice "Claude Code is already connected, from outside the cloud, so CodeCloud follows it instead of starting another.")))))

(defn- note-overdue-wait [state number]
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
   :start-agent (fn [state] (start-claude-code state nil))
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
   :host/start-agent (fn [state {:keys [prompt]}] (start-claude-code state prompt))
   :host/follow-an-agent (fn [state _message] (follow-an-agent state))})
