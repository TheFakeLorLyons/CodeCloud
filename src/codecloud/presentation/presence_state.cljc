(ns codecloud.presentation.presence-state
  "Where agents work, joined to the pages holding those paths, and which
  one the camera follows. Times are in milliseconds and passed in."
  (:require [clojure.set :as set]
            [clojure.string :as string]
            [codecloud.agents.presence :as agent-presence]
            [codecloud.agents.roster :as roster]))

(def initial
  ":awaiting is set while waiting to follow the next agent, :running? when
  it was started before. :tab-agents is {tab agent-id}, and :started
  {tab agent-name} for the agents running in shell tabs, connected or not."
  {:agents [] :pins [] :following nil :awaiting nil :waits-begun 0 :noticed-through nil
   :tab-agents {} :started {}})

(def read-lifetime agent-presence/read-lifetime)

(def change-lifetime agent-presence/change-lifetime)

(defn page-index [snapshot]
  (into {}
        (for [[page-id node] (:namespaces snapshot)
              {:keys [path]} (:files node)]
          [path page-id])))

(defn agent-named [presence agent-id]
  (some #(when (= agent-id (:id %)) %) (:agents presence)))

(defn- connected?
  "Hosts that don't send :connection send :present?."
  [{:keys [connection present?]}]
  (if connection (= :connected connection) (not (false? present?))))

(defn connected-agents
  "Newest first, without subagents or unnamed agents. The toolbar and the
  Coworkers pane both count these."
  [{:keys [agents]}]
  (->> agents
       (filter (fn [{:keys [id parent] :as agent-entry}]
                 (and (connected? agent-entry) (nil? parent) (not= agent-presence/unknown-agent-id id))))
       (sort-by (fn [{:keys [since]}] (- (or since 0))))))

(defn listed-agents
  "Leaves out those that left a while ago."
  [{:keys [agents]}]
  (remove #(= :departed (:connection %)) agents))

(defn agent-on-tour
  "Whichever was active last, also one that has left."
  [agents path]
  (some #(when (= path (:tour %)) %) agents))

(defn tour-maker
  "Whom a tour that has just appeared is from. An agent that wrote it with
  its own tools is known only when no other is connected. A model of one's
  own has none."
  [presence path]
  (let [[connected & more] (remove roster/assistant? (connected-agents presence))]
    (or (agent-on-tour (:agents presence) path)
        (when (empty? more) connected))))

(defn agent-status
  ":working within a minute of acting, then :idle. :ready before acting at
  all, :reconnecting while cut off, :disconnected once gone."
  [{:keys [connection calls active-at reads changes]} now]
  (cond
    (= :reconnecting connection) :reconnecting
    (contains? #{:disconnected :departed} connection) :disconnected
    (and active-at (< (- now active-at) agent-presence/working-window)) :working
    (and (zero? (or calls 0)) (nil? active-at) (empty? reads) (empty? changes)) :ready
    :else :idle))

(defn status-words [{:keys [doing intent parent]} status]
  (case status
    :working (if-let [work (or doing intent)] (str "Working: " work) "Working")
    :ready (if parent "Started, with nothing reported yet" "Connected and ready, with no task taken yet")
    :idle (if parent "Done for now" "Connected and idle")
    :reconnecting "Connection dropped, reconnecting"
    :disconnected "Disconnected"))

(defn subagent-words [{:keys [subagents-active subagents-created]} reporting]
  (let [at-work (or subagents-active 0)
        created (or subagents-created 0)]
    (if (not= :full reporting)
      "Subagents report only at Full reporting"
      (str "Subagents: "
           (if (zero? at-work) "none at work" (str at-work " at work"))
           ", "
           (cond
             (zero? created) "none created yet"
             (= 1 created) "1 created"
             :else (str created " created"))))))

(defn connected-words [presence]
  (let [connected (count (connected-agents presence))]
    (case connected
      0 "No agent connected"
      1 "1 agent connected"
      (str connected " agents connected"))))

(defn awaiting
  "`agent-name` comes first when several connect."
  ([presence agent-name] (awaiting presence agent-name nil))
  ([presence agent-name tab]
   (let [number (inc (:waits-begun presence 0))]
     (assoc presence
            :waits-begun number
            :awaiting (cond-> {:number number :agent agent-name :known (into #{} (map :id) (:agents presence))}
                        tab (assoc :tab tab))))))

(defn- newcomer
  "The newest agent unknown when the wait began."
  [{awaited :awaiting :as presence}]
  (when awaited
    (let [fresh (remove #(contains? (:known awaited) (:id %)) (connected-agents presence))
          awaited-name (:agent awaited)]
      (or (when awaited-name
            (some #(when (string/starts-with? (str (:name %)) awaited-name) %) fresh))
          (first fresh)))))

(defn received [presence {:keys [agents pins]}]
  (let [agent-ids (into #{} (map :id) agents)
        updated (cond-> (assoc presence :agents (vec agents) :pins (vec pins))
                  (not (contains? agent-ids (:following presence))) (assoc :following nil))
        awaited-tab (get-in updated [:awaiting :tab])]
    (if-let [arrived (newcomer updated)]
      (cond-> (assoc updated :following (:id arrived) :awaiting nil)
        awaited-tab (assoc-in [:tab-agents awaited-tab] (:id arrived)))
      updated)))

(defn launched
  "The agent may connect before this is reported."
  ([presence agent-name at] (launched presence agent-name at nil))
  ([presence agent-name at tab]
   (let [running? (and tab (= agent-name (get-in presence [:started tab])))
         presence (cond-> presence tab (assoc-in [:started tab] agent-name))
         report-lag-milliseconds 5000
         connected (some (fn [{connected-name :name :keys [since] :as agent-entry}]
                           (when (and (string/starts-with? (str connected-name) agent-name)
                                      since
                                      (>= since (- at report-lag-milliseconds)))
                             agent-entry))
                         (connected-agents presence))]
     (if connected
       (cond-> (assoc presence :following (:id connected) :awaiting nil)
         tab (assoc-in [:tab-agents tab] (:id connected)))
       (cond-> (awaiting presence agent-name tab)
         running? (assoc-in [:awaiting :running?] true))))))

(defn ended
  "The shell in `tab` is back at its prompt."
  [presence tab]
  (cond-> (update presence :started dissoc tab)
    (and tab (= tab (get-in presence [:awaiting :tab]))) (assoc :awaiting nil)))

(defn unconnected
  "{tab agent-name} of the agents running in shell tabs that the hub doesn't
  know. One that has just started may reach it yet."
  [{:keys [started tab-agents agents] awaited :awaiting}]
  (let [reached? (into #{} (comp (filter #(or (connected? %) (= :reconnecting (:connection %)))) (map :id)) agents)
        starting (when-not (:overdue? awaited) (:tab awaited))]
    (into {} (remove (fn [[tab _agent-name]] (or (= tab starting) (reached? (get tab-agents tab))))) started)))

(defn at-work
  "{:agent :tab}, {:tab} while it has yet to connect, or nil."
  [presence agent-name]
  (let [named? (fn [{connected-name :name}] (string/starts-with? (str connected-name) agent-name))
        connected (filter named? (connected-agents presence))
        tabs-by-agent (set/map-invert (:tab-agents presence))
        started-in-tab (some (fn [agent-entry]
                               (when-let [tab (tabs-by-agent (:id agent-entry))]
                                 {:agent agent-entry :tab tab}))
                             connected)
        {awaited-name :agent :keys [tab overdue?] :as awaited} (:awaiting presence)]
    (cond
      started-in-tab started-in-tab
      (seq connected) {:agent (first connected)}
      (and awaited awaited-name (not overdue?) (string/starts-with? awaited-name agent-name)) {:tab tab})))

(defn stopped [presence]
  (assoc presence :following nil :awaiting nil))

(defn chip-words
  "nil when no agent is followed or awaited."
  [{:keys [following] awaited :awaiting :as presence}]
  (let [followed (agent-named presence following)
        awaited-name (:agent awaited)]
    (cond
      followed (str "Following " (roster/agent-words "the agent" (:name followed))
                    (cond
                      (= :reconnecting (:connection followed)) ", reconnecting"
                      (contains? #{:disconnected :departed} (:connection followed)) ", disconnected"
                      (:doing followed) (str ", " (:doing followed))
                      (:place followed) nil
                      :else ", connected and yet to read a file"))
      (:overdue? awaited) (if awaited-name
                             (str (roster/agent-words awaited-name) " has not connected to CodeCloud's hub")
                             "No agent has connected to CodeCloud's hub")
      awaited (str "Waiting for " (if awaited-name (roster/agent-words "the agent" awaited-name) "an agent") " to connect"))))

(defn overdue? [{:keys [following] awaited :awaiting}]
  (boolean (and (nil? following) (:overdue? awaited))))

(defn change-notices
  "[notices latest]. The first call only sets the mark, so a view opened
  late raises none."
  [agents {:keys [open-paths dirty-paths tour-paths]} noticed-through]
  (let [changes (for [{agent-name :name :keys [changes]} agents
                      change changes]
                  (assoc change :agent (roster/agent-words agent-name)))
        latest (reduce max (or noticed-through 0) (map :at changes))]
    [(if (nil? noticed-through)
       []
       (->> changes
            (filter #(and (> (:at %) noticed-through) (or (contains? open-paths (:path %)) (contains? tour-paths (:path %)))))
            (sort-by :at)
            (map (fn [{:keys [agent path]}]
                   (cond
                     (contains? dirty-paths path)
                     (str agent " changed " path " on disk while edits made here are unsaved. "
                          "Saving them, VS Code asks whether to overwrite the agent's change.")

                     (contains? tour-paths path)
                     (str agent " changed " path " by itself, outside the tour.")

                     :else
                     (str agent " changed " path ", which is open here."))))
            distinct
            vec))
     latest]))

(defn followed-place
  "{:namespace-id :path :line :whole?}, or nil when the followed agent
  hasn't moved."
  [before after page-of-path visible-ids]
  (let [following (:following after)
        before-place (:place (agent-named before following))
        after-place (:place (agent-named after following))
        page-id (get page-of-path (:path after-place))]
    (when (and following after-place (not= before-place after-place) (contains? visible-ids page-id))
      (cond-> {:namespace-id page-id :path (:path after-place) :line (:line after-place)}
        (:whole? after-place) (assoc :whole? true)))))

(defn activity [{:keys [agents pins]} most-shown]
  (let [by-id (into {} (map (juxt :id identity)) agents)]
    (->> (concat (for [agent-entry agents
                       reading (:reads agent-entry)
                       :when (:path reading)]
                   (assoc reading :kind :read :agent agent-entry))
                 (for [agent-entry agents
                       change (:changes agent-entry)]
                   (assoc change :kind :change :agent agent-entry))
                 (for [pin pins]
                   (assoc pin :kind :pin :agent (get by-id (:agent-id pin)))))
         (sort-by (comp - :at))
         (take most-shown)
         vec)))

(defn fade
  "1 when new, 0 at the end, falling faster as it ages."
  [at now lifetime]
  (let [age (/ (max 0 (- now at)) lifetime)]
    (if (>= age 1) 0 (- 1 (* age age)))))

(defn page-changes
  "{page-id {:added :removed :whole? :agents}}. :whole? when the changed
  lines aren't known."
  [{:keys [agents]} page-of-path now]
  (reduce (fn [totals [agent-name {:keys [path added removed at]}]]
            (let [page-id (get page-of-path path)]
              (if (and page-id (pos? (fade at now change-lifetime)))
                (update totals page-id (fn [{:keys [whole?] :as total}]
                                         (-> (merge {:added 0 :removed 0 :whole? false :agents []} total)
                                             (update :added + (or added 0))
                                             (update :removed + (or removed 0))
                                             (assoc :whole? (or whole? (nil? added)))
                                             (update :agents #(if (some #{agent-name} %) % (conj % agent-name))))))
                totals)))
          {}
          (for [{agent-name :name :keys [changes]} agents
                change changes]
            [agent-name change])))

(defn agent-color [hue theme-name]
  (if (= :day theme-name) [0.58 0.16 hue] [0.78 0.13 hue]))
