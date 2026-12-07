(ns codecloud.agents.roster
  "The agents connected to the hub, one per MCP session, and how each
  stands. Times are milliseconds passed in, keeping the bookkeeping pure.")

(def ^:private client-names
  "How people call the MCP clients that introduce themselves by these
  names in `initialize`."
  {"claude-code" "Claude Code"
   "opencode" "opencode"
   "codex-mcp-client" "Codex"
   "codex" "Codex"
   "Visual Studio Code" "VS Code"
   "Visual Studio Code - Insiders" "VS Code Insiders"
   "cursor-vscode" "Cursor"
   "gemini-cli-mcp-client" "Gemini CLI"
   "mcp-inspector" "MCP Inspector"})

(defn agent-name
  "What to call the agent whose `initialize` carried `client-info`, a map
  with string keys."
  [client-info]
  (let [client (when (map? client-info) client-info)]
    (or (get client-names (get client "name"))
        (not-empty (get client "title"))
        (not-empty (get client "name"))
        "An agent")))

(def reconnect-grace-milliseconds
  "How long an agent that listened on an event stream counts as reconnecting
  after its last stream closed."
  3000)

(def quiet-limit-milliseconds
  "How long after it last spoke an agent that never listens counts as
  connected, once it has called a tool."
  (* 10 60 1000))

(def connecting-limit-milliseconds
  "How long a session that neither listened nor called a tool counts as
  connecting before it counts as gone."
  60000)

(defn opened
  "The roster with session `session-id`, opened in revision `version` by the
  agent `client-info` describes. An earlier session of that agent without an
  open stream is replaced, named in :supersedes."
  [roster session-id client-info version now]
  (let [agent-label (agent-name client-info)
        client (get client-info "name")
        settle-milliseconds 5000
        stale (when client
                (keep (fn [[other-id {other-client :client other-name :name :keys [streams listened? seen-at]}]]
                        (when (and (= client other-client) (= agent-label other-name) (zero? streams)
                                   (or listened? (> (- now seen-at) settle-milliseconds)))
                          other-id))
                      roster))]
    (assoc (apply dissoc roster stale)
           session-id {:name agent-label
                       :client client
                       :client-version (get client-info "version")
                       :protocol-version version
                       :opened-at now
                       :seen-at now
                       :streams 0
                       :calls 0
                       :supersedes (vec stale)})))

(defn- revise [roster session-id change]
  (if (contains? roster session-id)
    (update roster session-id change)
    roster))

(defn seen [roster session-id now]
  (revise roster session-id #(assoc % :seen-at now)))

(defn called [roster session-id now]
  (revise roster session-id #(-> % (assoc :seen-at now) (update :calls inc))))

(defn listening
  "The roster after session `session-id` opened an event stream."
  [roster session-id now]
  (revise roster session-id #(-> % (assoc :seen-at now :listened? true) (update :streams inc))))

(defn stopped-listening
  "The roster after one of session `session-id`'s event streams closed."
  [roster session-id now]
  (revise roster session-id #(-> % (assoc :seen-at now) (update :streams (fn [streams] (max 0 (dec streams)))))))

(defn closed [roster session-id]
  (dissoc roster session-id))

(defn status
  "How `session` stands at `now`: :connected while listening, or after a
  tool call within the quiet limit for one that never listens; :reconnecting
  just after its last stream closed; :connecting while new; else :gone."
  [{:keys [streams seen-at listened? calls]} now]
  (let [quiet (- now seen-at)]
    (cond
      (pos? streams) :connected
      listened? (if (< quiet reconnect-grace-milliseconds) :reconnecting :gone)
      (pos? calls) (if (< quiet quiet-limit-milliseconds) :connected :gone)
      (< quiet connecting-limit-milliseconds) :connecting
      :else :gone)))

(defn present?
  "True while a session's agent is connected or reconnecting."
  [session now]
  (contains? #{:connected :reconnecting} (status session now)))

(defn next-change
  "When the soonest session will change status with nothing more said, in
  milliseconds from `now`, as a lost stream's grace runs out, or nil when
  none will."
  [roster now]
  (let [changes (keep (fn [[_session-id {:keys [streams seen-at listened? calls]}]]
                        (when (zero? streams)
                          (let [limit (cond
                                        listened? reconnect-grace-milliseconds
                                        (pos? calls) quiet-limit-milliseconds
                                        :else connecting-limit-milliseconds)
                                due (- (+ seen-at limit) now)]
                            (when (pos? due) due))))
                      roster)]
    (when (seq changes)
      (reduce min changes))))

(defn forgotten
  "The roster without sessions that have listened on no stream and said
  nothing for a day; an agent coming back after that opens a new
  session."
  [roster now]
  (let [forget-after-milliseconds (* 24 60 60 1000)]
    (into {}
          (remove (fn [[_session-id {:keys [streams seen-at]}]]
                    (and (zero? streams) (> (- now seen-at) forget-after-milliseconds))))
          roster)))

(defn present-agents
  "The agents present at `now`, earliest first, each {:session :name :since
  :calls :status}. Agents sharing a name are numbered, as Claude Code and
  Claude Code 2."
  [roster now]
  (let [present (->> roster
                     (keep (fn [[session-id session]]
                             (let [session-status (status session now)]
                               (when (contains? #{:connected :reconnecting} session-status)
                                 [session-id (assoc session :status session-status)]))))
                     (sort-by (fn [[session-id session]] [(:opened-at session) session-id])))]
    (first
     (reduce (fn [[agents seen-names] [session-id {label :name :keys [opened-at calls] session-status :status}]]
               (let [occurrence (inc (get seen-names label 0))]
                 [(conj agents {:session session-id
                                :name (if (= 1 occurrence) label (str label " " occurrence))
                                :since opened-at
                                :calls calls
                                :status session-status})
                  (assoc seen-names label occurrence)]))
             [[] {}]
             present))))

(defn connected-count
  "How many of `agents`, as present-agents lists them, are connected, as
  the status bar counts them."
  [agents]
  (count (filter #(= :connected (:status %)) agents)))
