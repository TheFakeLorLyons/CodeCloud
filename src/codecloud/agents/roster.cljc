(ns codecloud.agents.roster
  "The agents connected to the hub, one for each MCP session. Times are
  milliseconds passed in.")

(def assistant-client
  "The name a model of one's own connects by."
  "codecloud-assistant")

(defn assistant? [{:keys [client]}]
  (= assistant-client client))

(def ^:private client-names
  "What people call the clients that introduce themselves so."
  {"claude-code" "Claude Code"
   "opencode" "opencode"
   "codex-mcp-client" "Codex"
   "codex" "Codex"
   "Visual Studio Code" "VS Code"
   "Visual Studio Code - Insiders" "VS Code Insiders"
   "cursor-vscode" "Cursor"
   "gemini-cli-mcp-client" "Gemini CLI"
   "mcp-inspector" "MCP Inspector"})

(def ^:private unnamed
  "An agent that doesn't introduce itself."
  "An agent")

(defn agent-name
  "`client-info` is from initialize, with string keys."
  [client-info]
  (let [client (when (map? client-info) client-info)]
    (or (get client-names (get client "name"))
        (not-empty (get client "title"))
        (not-empty (get client "name"))
        unnamed)))

(defn agent-words
  "How a sentence names an agent, whichever it is, as \"The agent (Codex)\".
  Lists and badges have the name alone. `noun` is for the middle of one."
  ([agent-name] (agent-words "The agent" agent-name))
  ([noun agent-name]
   (if (contains? #{nil unnamed} agent-name)
     noun
     (str noun " (" agent-name ")"))))

(def reconnect-grace-milliseconds
  "How long an agent counts as reconnecting after its last stream closed."
  3000)

(def ^:private quiet-limit-milliseconds
  "For agents that never listen: connected this long after they last spoke."
  (* 10 60 1000))

(def ^:private connecting-limit-milliseconds
  "For a session that neither listened nor called a tool."
  60000)

(defn opened
  "Replaces an earlier session of the same agent without a stream, named in
  :supersedes."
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

(defn listening [roster session-id now]
  (revise roster session-id #(-> % (assoc :seen-at now :listened? true) (update :streams inc))))

(defn stopped-listening [roster session-id now]
  (revise roster session-id #(-> % (assoc :seen-at now) (update :streams (fn [streams] (max 0 (dec streams)))))))

(defn closed [roster session-id]
  (dissoc roster session-id))

(defn- stays?
  "A model of one's own doesn't listen either, but it closes its session
  itself."
  [{:keys [calls] :as session}]
  (and (assistant? session) (pos? calls)))

(defn status
  ":connected, :reconnecting, :connecting, or :gone. An agent that never
  listens is connected for a while after each tool call."
  [{:keys [streams seen-at listened? calls] :as session} now]
  (let [quiet (- now seen-at)]
    (cond
      (or (pos? streams) (stays? session)) :connected
      listened? (if (< quiet reconnect-grace-milliseconds) :reconnecting :gone)
      (pos? calls) (if (< quiet quiet-limit-milliseconds) :connected :gone)
      (< quiet connecting-limit-milliseconds) :connecting
      :else :gone)))

(defn present?
  "Connected or reconnecting."
  [session now]
  (contains? #{:connected :reconnecting} (status session now)))

(defn next-change
  "Milliseconds until a status changes by itself, or nil."
  [roster now]
  (let [changes (keep (fn [[_session-id {:keys [streams seen-at listened? calls] :as session}]]
                        (when (and (zero? streams) (not (stays? session)))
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
  "Drops sessions quiet for a day."
  [roster now]
  (let [forget-after-milliseconds (* 24 60 60 1000)]
    (into {}
          (remove (fn [[_session-id {:keys [streams seen-at]}]]
                    (and (zero? streams) (> (- now seen-at) forget-after-milliseconds))))
          roster)))

(defn present-agents
  "[{:session :name :since :calls :status}], earliest first. Twins are
  numbered, as Claude Code 2."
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

(defn connected-count [agents]
  (count (filter #(= :connected (:status %)) agents)))
