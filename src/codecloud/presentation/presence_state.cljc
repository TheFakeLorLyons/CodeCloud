(ns codecloud.presentation.presence-state
  "Where agents work, as the cloud shows it: presence joined to the pages
  holding its paths, the agent the camera follows, notices for changes to
  open files, and the Coworkers list. Times are milliseconds passed in."
  (:require [clojure.string :as string]
            [codecloud.agents.presence :as agent-presence]))

(def initial
  "The presence before the host says anything. While :awaiting, the cloud
  waits to follow the next agent to connect."
  {:agents [] :pins [] :following nil :awaiting nil :waits-begun 0 :pane-open? false :noticed-through nil})

(def read-lifetime
  "How long a read's band shows, in milliseconds."
  agent-presence/read-lifetime)

(def change-lifetime
  "How long a change's glow shows, in milliseconds."
  agent-presence/change-lifetime)

(defn page-index
  "Map from the path of every file of `snapshot` to the id of its page."
  [snapshot]
  (into {}
        (for [[page-id node] (:namespaces snapshot)
              {:keys [path]} (:files node)]
          [path page-id])))

(defn agent-named [presence agent-id]
  (some #(when (= agent-id (:id %)) %) (:agents presence)))

(defn- connected?
  "True while an agent is connected, as its :connection says, or, from a
  host that does not say, while it is present."
  [{:keys [connection present?]}]
  (if connection (= :connected connection) (not (false? present?))))

(defn connected-agents
  "The connected agents a person can follow, newest first, leaving out
  subagents and the agent CodeCloud could not name. The toolbar and the
  Coworkers pane both count these, so they agree."
  [{:keys [agents]}]
  (->> agents
       (filter (fn [{:keys [id parent] :as agent-entry}]
                 (and (connected? agent-entry) (nil? parent) (not= agent-presence/unknown-agent-id id))))
       (sort-by (fn [{:keys [since]}] (- (or since 0))))))

(defn listed-agents
  "The agents the Coworkers pane lists: all but those that left a while
  ago."
  [{:keys [agents]}]
  (remove #(= :departed (:connection %)) agents))

(defn agent-status
  "How an agent stands at `now`: :working within a minute of acting, :ready
  while connected and yet to act, :idle while connected after that,
  :reconnecting while briefly cut off, :disconnected once gone."
  [{:keys [connection calls active-at reads changes]} now]
  (cond
    (= :reconnecting connection) :reconnecting
    (contains? #{:disconnected :departed} connection) :disconnected
    (and active-at (< (- now active-at) agent-presence/working-window)) :working
    (and (zero? (or calls 0)) (nil? active-at) (empty? reads) (empty? changes)) :ready
    :else :idle))

(defn status-words
  "What the Coworkers pane says of an agent that stands at `status`."
  [{:keys [doing intent parent]} status]
  (case status
    :working (if-let [work (or doing intent)] (str "Working: " work) "Working")
    :ready (if parent "Started, with nothing reported yet" "Connected and ready, with no task taken yet")
    :idle (if parent "Done for now" "Connected and idle")
    :reconnecting "Connection dropped, reconnecting"
    :disconnected "Disconnected"))

(defn subagent-words
  "What the Coworkers pane says of an agent's subagents: how many work
  now and how many it created, which only Full reporting reports."
  [{:keys [subagents-active subagents-created]} reporting]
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

(defn connected-words
  "How many agents are connected, as the Coworkers pane heads its list."
  [presence]
  (let [connected (count (connected-agents presence))]
    (case connected
      0 "No agent connected"
      1 "1 agent connected"
      (str connected " agents connected"))))

(defn awaiting
  "The presence waiting to follow the next agent to connect, any one not
  among those it lists now. `agent-name` names the agent a command just
  started, which comes first when several connect."
  [presence agent-name]
  (let [number (inc (:waits-begun presence 0))]
    (assoc presence
           :waits-begun number
           :awaiting {:number number :agent agent-name :known (into #{} (map :id) (:agents presence))})))

(defn- newcomer
  "The agent `presence` waits for once it connected: the newest connected
  agent unknown when the wait began, one called by the name awaited
  first."
  [{awaited :awaiting :as presence}]
  (when awaited
    (let [fresh (remove #(contains? (:known awaited) (:id %)) (connected-agents presence))
          awaited-name (:agent awaited)]
      (or (when awaited-name
            (some #(when (string/starts-with? (str (:name %)) awaited-name) %) fresh))
          (first fresh)))))

(defn received
  "The presence after the host's `message`, still following the agent the
  person chose while that agent stays, and following the agent awaited
  once it connects."
  [presence {:keys [agents pins]}]
  (let [agent-ids (into #{} (map :id) agents)
        updated (cond-> (assoc presence :agents (vec agents) :pins (vec pins))
                  (not (contains? agent-ids (:following presence))) (assoc :following nil))]
    (if-let [arrived (newcomer updated)]
      (assoc updated :following (:id arrived) :awaiting nil)
      updated)))

(defn launched
  "The presence after a command started the agent called `agent-name` at
  `at`: following that agent when it connected already, at most a few
  seconds before the command's report came, else waiting for it."
  [presence agent-name at]
  (let [report-lag-milliseconds 5000
        connected (some (fn [{connected-name :name :keys [since] :as agent-entry}]
                          (when (and (string/starts-with? (str connected-name) agent-name)
                                     since
                                     (>= since (- at report-lag-milliseconds)))
                            agent-entry))
                        (connected-agents presence))]
    (if connected
      (assoc presence :following (:id connected) :awaiting nil)
      (awaiting presence agent-name))))

(defn stopped
  "The presence following no agent and waiting for none."
  [presence]
  (assoc presence :following nil :awaiting nil))

(defn chip-words
  "What the cloud says of the agent the camera follows or waits for, and
  that none connected once the wait is overdue; nil when there is neither."
  [{:keys [following] awaited :awaiting :as presence}]
  (let [followed (agent-named presence following)
        awaited-name (:agent awaited)]
    (cond
      followed (str "Following " (:name followed)
                    (cond
                      (= :reconnecting (:connection followed)) ", reconnecting"
                      (contains? #{:disconnected :departed} (:connection followed)) ", disconnected"
                      (:doing followed) (str ", " (:doing followed))
                      (:place followed) nil
                      :else ", connected and yet to read a file"))
      (:overdue? awaited) (if awaited-name
                             (str awaited-name " has not connected to CodeCloud's hub")
                             "No agent has connected to CodeCloud's hub")
      awaited (str "Waiting for " (or awaited-name "an agent") " to connect"))))

(defn overdue?
  "True while the cloud follows no agent and has waited too long for one
  to connect."
  [{:keys [following] awaited :awaiting}]
  (boolean (and (nil? following) (:overdue? awaited))))

(defn change-notices
  "[notices latest] for changes `agents` made after `noticed-through` to
  files among `open-paths`. Before anything was noticed every change
  counts as seen, so a view opening late raises no notice."
  [agents open-paths dirty-paths noticed-through]
  (let [changes (for [{agent-name :name :keys [changes]} agents
                      change changes]
                  (assoc change :agent-name agent-name))
        latest (reduce max (or noticed-through 0) (map :at changes))]
    [(if (nil? noticed-through)
       []
       (->> changes
            (filter #(and (> (:at %) noticed-through) (contains? open-paths (:path %))))
            (sort-by :at)
            (map (fn [{:keys [agent-name path]}]
                   (if (contains? dirty-paths path)
                     (str agent-name " changed " path " on disk while edits made here are unsaved. "
                          "Saving them, VS Code asks whether to overwrite the agent's change.")
                     (str agent-name " changed " path ", which is open here."))))
            distinct
            vec))
     latest]))

(defn followed-place
  "Where the camera goes to keep up with the followed agent after the
  presence went from `before` to `after`, as {:namespace-id :path :line},
  with :whole? for a whole-file read, else nil."
  [before after page-of-path visible-ids]
  (let [following (:following after)
        before-place (:place (agent-named before following))
        after-place (:place (agent-named after following))
        page-id (get page-of-path (:path after-place))]
    (when (and following after-place (not= before-place after-place) (contains? visible-ids page-id))
      (cond-> {:namespace-id page-id :path (:path after-place) :line (:line after-place)}
        (:whole? after-place) (assoc :whole? true)))))

(defn place-location
  "A flight's destination for `place`, {:path :line}, as {:namespace-id
  :path :line}, or nil when no page holds its file."
  [page-of-path place]
  (when-let [page-id (get page-of-path (:path place))]
    {:namespace-id page-id :path (:path place) :line (max 1 (or (:line place) 1))}))

(defn activity
  "What agents did lately, newest first, at most `most-shown`, each a
  :read, :change, or :pin with the :agent that did it."
  [{:keys [agents pins]} most-shown]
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
  "The share of its strength a mark made at `at` keeps at `now` over
  `lifetime`, all of it when new, falling faster as it ages, and none at
  the end."
  [at now lifetime]
  (let [age (/ (max 0 (- now at)) lifetime)]
    (if (>= age 1) 0 (- 1 (* age age)))))

(defn page-changes
  "For each page with a change still showing at `now`, {:added :removed
  :whole? :agents}, :whole? when a change of unknown lines touched it."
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

(defn agent-color
  "The Oklch color of an agent of `hue` on `theme-name`'s sky, darker by
  day so it holds against light pages."
  [hue theme-name]
  (if (= :day theme-name) [0.58 0.16 hue] [0.78 0.13 hue]))
