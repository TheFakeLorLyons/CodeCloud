(ns codecloud.agents.hub
  "The MCP hub agents connect to, over HTTP. It serves the cloud's tools
  and wavescope's, and keeps track of where agents work. It knows nothing
  of VS Code."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.agents.cloud-tools :as cloud-tools]
            [codecloud.agents.mcp :as mcp]
            [codecloud.agents.presence :as presence]
            [codecloud.agents.roster :as roster]
            [codecloud.agents.tools :as tools]
            [codecloud.io.files :as files]
            [codecloud.io.mcp-http :as mcp-http]
            [codecloud.io.mcp-stdio :as mcp-stdio]
            [codecloud.io.task :as task]
            [goog.object :as gobj]))

(def endpoint "/mcp")

(defn- log! [{:keys [config]} text]
  (when-let [log-line! (:log! config)]
    (log-line! text)))

(defn- reporting [{:keys [config]}]
  (if-let [level (:reporting config)] (level) :full))

(defn- wish
  "What the person wants by a setting, nil where there are none."
  [{:keys [config]} setting]
  (when-let [read-setting (get config setting)] (read-setting)))

(defn- wavescope-bands [{:keys [config]}]
  (if-let [bands (:wavescope-bands config)] (bands) :fine))

;; Paths

(defn- existing-path [candidate]
  (-> (.access (.-promises fs) candidate)
      (task/then (fn [_] candidate))
      (task/recover (fn [_error] nil))))

(defn- absolute-path
  "Within the first root that holds it, or else the first root."
  [roots given]
  (if (path/isAbsolute given)
    (task/resolved (path/normalize given))
    (task/then (task/all (map #(existing-path (path/resolve % given)) roots))
               (fn [found] (or (some identity found) (path/resolve (first roots) given))))))

(defn- real-path
  "Follows links. Unchanged when nothing is there."
  [candidate]
  (task/recover (.realpath (.-promises fs) candidate) (fn [_error] candidate)))

(defn- within? [folder candidate]
  (let [relative (path/relative folder candidate)]
    (not (or (= ".." relative)
             (string/starts-with? relative (str ".." (.-sep path)))
             (path/isAbsolute relative)))))

(defn- inside-roots
  "Rejects paths outside the workspace, once links are followed."
  [roots absolute]
  (task/then (task/all (cons (real-path absolute) (map real-path roots)))
             (fn [[real-candidate & real-roots]]
               (if (some #(within? % real-candidate) real-roots)
                 absolute
                 (task/rejected (js/Error. (str absolute " lies outside the workspace folders, "
                                                "which are the only places the hub reads")))))))

(defn- resolved-arguments
  "Makes every path absolute, and checks it is in the workspace."
  [roots tool-name arguments]
  (let [completed (if (and (= "get_important_positions" tool-name)
                           (not (contains? arguments "file"))
                           (not (contains? arguments "directory")))
                    (assoc arguments "directory" (first roots))
                    arguments)
        path-keys (filter #(string? (get completed %)) tools/path-arguments)]
    (if (empty? roots)
      (task/rejected (js/Error. "No folder is open in VS Code, so the hub has nothing to read"))
      (task/then (task/all (map (fn [path-key]
                                  (-> (absolute-path roots (get completed path-key))
                                      (task/then #(inside-roots roots %))
                                      (task/then (fn [checked] [path-key checked]))))
                                path-keys))
                 #(into completed %)))))

(defn- described-target
  "For the log."
  [roots arguments]
  (let [target (some #(let [value (get arguments %)] (when (string? value) value))
                     ["file" "directory" "page" "name" "from" "folder"])]
    (cond
      (not (string? target)) nil
      (and (seq roots) (path/isAbsolute target)) (let [relative-target (files/relative-path (first roots) target)]
                                                   (if (string/blank? relative-target) "the workspace" relative-target))
      :else target)))

;; Agents and presence

(defn- present-agents [{:keys [state]}]
  (if-let [http-server (:http @state)]
    (roster/present-agents (mcp-http/roster-of http-server) (js/Date.now))
    []))

(defn- present-sessions [hub]
  (into #{} (map :session) (present-agents hub)))

(defn- session-statuses
  "As codecloud.agents.presence/summary takes them."
  [hub]
  (into {} (map (fn [{:keys [session status calls]}] [session {:status status :calls calls}])) (present-agents hub)))

(defn- agent-of [{:keys [state] :as hub} session-id]
  (let [session (some-> (:http @state) mcp-http/roster-of (get session-id))
        listed (some #(when (= session-id (:session %)) %) (present-agents hub))]
    {:id session-id
     :name (or (:name listed) (:name session) "An agent")
     :client (:client session)}))

(defn presence-summary [{:keys [state] :as hub}]
  (presence/summary (:presence @state) (js/Date.now) (session-statuses hub)))

(defn- revise-presence! [{:keys [state config] :as hub} revise]
  (swap! state update :presence revise)
  (when-let [on-presence (:on-presence config)]
    (on-presence (presence-summary hub))))

(defn- record-reads!
  "`readings` are {:path :start :end :line :doing}, :path absolute."
  [hub session-id readings]
  (when (seq readings)
    (let [reader (agent-of hub session-id)
          now (js/Date.now)]
      (revise-presence! hub (fn [current]
                              (reduce (fn [so-far reading]
                                        (presence/read-by so-far reader (update reading :path #(some-> % path/normalize)) now))
                                      current
                                      readings))))))

(defn- show-effect!
  "What announce_work, point_out, and the tour's tools say of the agent."
  [hub session-id {:keys [kind line intent note doing listens?] effect-path :path named :name}]
  (let [caller (agent-of hub session-id)
        now (js/Date.now)
        place (some-> effect-path path/normalize)
        ;; Below :full, subagents leave reporting to their agent, so a name
        ;; one sends anyway joins that agent's badge.
        subagent-name (when (= :full (reporting hub)) named)]
    (revise-presence! hub (fn [current]
                            (case kind
                              :announce (presence/announced current
                                                            (if subagent-name
                                                              {:id (str session-id "/" subagent-name)
                                                               :name subagent-name
                                                               :client (:client caller)
                                                               :parent session-id}
                                                              caller)
                                                            {:path place :line line :intent intent}
                                                            now)
                              :pin (presence/pinned current caller {:path place :line line :note note} now)
                              :tour (presence/on-tour current caller {:path place :doing doing :listens? listens?} now)
                              current)))))

(defn note-change!
  "For a change no person made, {:path :start :end :added :removed}. Goes
  to the agent that touched the file last. True when it counted, which
  needs an agent connected."
  [{:keys [state config] :as hub} {changed-path :path :keys [start end added removed] :as change}]
  (boolean
   (when (and changed-path (seq (present-agents hub)))
     (let [now (js/Date.now)
           credit (presence/credited (:presence @state) (path/normalize changed-path) now)
           credited-name (some-> (get-in @state [:presence :agents credit]) :name)
           roots ((:roots config))]
       (revise-presence! hub #(presence/changed % (assoc change :path (path/normalize changed-path)) now))
       (log! hub (str (or credited-name "An agent CodeCloud could not name") " changed "
                      (described-target roots {"file" changed-path})
                      (cond
                        (nil? start) ", its lines unknown"
                        (= start end) (str ", line " start ", +" added " \u2212" removed)
                        :else (str ", lines " start "-" end ", +" added " \u2212" removed))
                      (when credited-name ", by CodeCloud's guess"))))
     true)))

(defn dismiss-pin! [hub pin-id]
  (revise-presence! hub #(presence/unpinned % pin-id)))

(defn- expire-presence!
  "Hands the presence on when it changed, or with `announce?`."
  [{:keys [state] :as hub} announce?]
  (let [before (:presence @state)
        after (presence/expired before (present-sessions hub) (js/Date.now))]
    (when (or announce? (not= before after))
      (revise-presence! hub (constantly after)))))

;; wavescope

(defn- wavescope!
  "Resolves to its client, starting it if needed. Calls share one start."
  [{:keys [state config] :as hub}]
  (or (:wavescope @state)
      (let [{:keys [command arguments environment]} (:wavescope config)
            starting (-> (mcp-stdio/start! {:command command
                                            :arguments arguments
                                            :environment environment
                                            :working-directory (first ((:roots config)))
                                            :client-info {"name" "codecloud" "version" (:version config)}
                                            :on-log #(log! hub (str "wavescope: " %))
                                            :on-exit (fn [_client reason]
                                                       (swap! state dissoc :wavescope)
                                                       (when-not (:stopping? @state)
                                                         (log! hub (str "wavescope ended, since " reason
                                                                        "; it starts again on the next call."))))})
                         (task/recover (fn [error]
                                         (swap! state dissoc :wavescope)
                                         (task/rejected (js/Error. (str "wavescope did not start: " (task/error-text error)))))))]
        (swap! state assoc :wavescope starting)
        starting)))

(defn- read-texts
  "{path text}, a batch at a time to keep few files open. Leaves out what
  can't be read."
  [read-text paths]
  (let [batch-size 64]
    (reduce (fn [so-far batch]
              (task/then so-far
                         (fn [texts]
                           (task/then (task/all (map (fn [file-path]
                                                       (task/then (read-text file-path) (fn [text] [file-path text])))
                                                     batch))
                                      (fn [pairs] (into texts (filter second) pairs))))))
            (task/resolved {})
            (partition-all batch-size paths))))

(defn- with-texts
  "The context with the texts the tool needs, and those that they name in
  turn, as a tour names files."
  ([context tool-name arguments] (with-texts (assoc context :texts {}) tool-name arguments #{}))
  ([context tool-name arguments asked]
   (let [paths (into [] (comp (distinct) (remove asked)) (cloud-tools/paths-to-read context tool-name arguments))]
     (if (empty? paths)
       (task/resolved context)
       (task/then (read-texts (:read-text context) paths)
                  #(with-texts (update context :texts into %) tool-name arguments (into asked paths)))))))

(defn- answer-from-cloud! [{:keys [config] :as hub} session-id tool-name arguments]
  (if-let [cloud (:cloud config)]
    (task/then (cloud)
               (fn [context]
                 (if (nil? context)
                   (mcp/failed-result "No folder is open in VS Code, so there is no cloud to read.")
                   (task/then (with-texts context tool-name arguments)
                              (fn [context]
                                (let [context (assoc context :now (js/Date.now) :presence (presence-summary hub) :caller session-id
                                                     :listen-on-tours? (wish hub :listen-on-tours?))
                                      in-folder (fn [relative]
                                                  (when (and relative (:root context)) (path/resolve (:root context) relative)))
                                      {:keys [text error effect]} (cloud-tools/answer context tool-name arguments)
                                      write-all! #(task/all (map (fn [[written-path written]] ((:write-text! context) written-path written)) %))]
                                  (cond
                                    error (mcp/failed-result error)
                                    effect (task/then (write-all! (:writes effect))
                                                      (fn [_]
                                                        (show-effect! hub session-id (update effect :path in-folder))
                                                        (mcp/text-result text)))
                                    :else (do (record-reads! hub session-id
                                                             (map #(update % :path in-folder)
                                                                  (cloud-tools/touched-places context tool-name arguments)))
                                              (mcp/text-result text)))))))))
    (task/resolved (mcp/failed-result "This hub serves no cloud."))))

(defn- run-cloud-tool!
  "Those that write wait for each other, or two calls at once would lose
  what the first wrote."
  [{:keys [state] :as hub} session-id tool-name arguments]
  (let [answer! #(answer-from-cloud! hub session-id tool-name arguments)]
    (if (cloud-tools/writes? tool-name)
      (:writing (swap! state update :writing #(-> (or % (task/resolved nil))
                                                  (task/recover (fn [_error] nil))
                                                  (task/then (fn [_] (answer!))))))
      (answer!))))

(defn- shown-range
  "Zero-based [first last] of the lines shown in full, or nil."
  [result]
  (let [text (get-in result ["content" 0 "text"])]
    (when (and (string? text) (string/starts-with? text "{"))
      (let [parsed (try (js/JSON.parse text) (catch :default _error nil))
            fine-range (when (object? parsed) (gobj/getValueByKeys parsed "bands" "fine" "range"))]
        (when (array? fine-range) (vec fine-range))))))

(defn- record-wavescope-read! [hub session-id tool-name resolved result]
  (when-not (get result "isError")
    (when-let [reading (tools/wavescope-read tool-name resolved (shown-range result))]
      (record-reads! hub session-id [reading]))))

(defn- reshaped-answer
  "A summary's lines in order, and only the fine band unless all are wanted."
  [hub tool-name result]
  (let [text (get-in result ["content" 0 "text"])
        with-text (fn [new-text] (assoc-in result ["content" 0 "text"] new-text))]
    (cond
      (or (get result "isError") (not (string? text))) result
      (= "get_summary_at_scale" tool-name) (with-text (tools/summary-by-line text))
      (and (contains? tools/band-tools tool-name) (= :fine (wavescope-bands hub)))
      (if-let [parsed (try (js->clj (js/JSON.parse text)) (catch :default _error nil))]
        (with-text (js/JSON.stringify (clj->js (tools/fine-band-only parsed)) nil 2))
        result)
      :else result)))

(defn- with-workspace-paths
  "wavescope names files from the folder searched, and those names would
  fail when passed back to the hub. Safe for any tool's answer."
  [workspace-roots tool-name {:strs [directory file]} wavescope-result]
  (let [answer-text (get-in wavescope-result ["content" 0 "text"])
        positions-answer (when (and (= "get_important_positions" tool-name) directory (not file)
                                    (not (get wavescope-result "isError")) (string? answer-text))
                           (try (js->clj (js/JSON.parse answer-text)) (catch :default _parse-error nil)))]
    (if-not positions-answer
      wavescope-result
      (let [searched-folder (files/relative-path (first workspace-roots) directory)]
        (assoc-in wavescope-result ["content" 0 "text"]
                  (js/JSON.stringify (clj->js (tools/positions-under positions-answer searched-folder)) nil 2))))))

(defn- run-wavescope-tool! [hub session-id roots tool-name arguments]
  (task/then (resolved-arguments roots tool-name arguments)
             (fn [resolved]
               (-> (wavescope! hub)
                   (task/then #(mcp-stdio/call-tool! % tool-name resolved))
                   (task/then (fn [result]
                                (record-wavescope-read! hub session-id tool-name resolved result)
                                (reshaped-answer hub tool-name (with-workspace-paths roots tool-name resolved result))))))))

(defn- run-cursor-tool!
  "Tells wavescope first where the caret is."
  [{:keys [config] :as hub} session-id roots tool-name arguments]
  (let [{:keys [latest by-file]} (when-let [carets (:carets config)] (carets))
        named (get arguments "file")]
    (if (and (nil? named) (nil? latest))
      (task/rejected (js/Error. (str "The person has not placed a caret in a file since CodeCloud started. "
                                     "Name a file and line with query_wavelet_context instead.")))
      (task/then (resolved-arguments roots tool-name (cond-> arguments (nil? named) (assoc "file" (:file latest))))
                 (fn [resolved]
                   (let [file (get resolved "file")]
                     (if-let [caret (get by-file (path/normalize file))]
                       (-> (wavescope! hub)
                           (task/then (fn [client]
                                        (task/then (mcp-stdio/call-tool! client "update_cursor_position"
                                                                         {"file" file "line" (:line caret) "column" (:column caret)})
                                                   (fn [_] (mcp-stdio/call-tool! client tool-name resolved)))))
                           (task/then (fn [result]
                                        (record-wavescope-read! hub session-id tool-name (assoc resolved "center" (:line caret)) result)
                                        (reshaped-answer hub tool-name result))))
                       (task/rejected (js/Error. (str "The person's caret has not been in " (described-target roots resolved)
                                                      " since CodeCloud started"
                                                      (when latest (str "; it is in " (described-target roots {"file" (:file latest)})))
                                                      "."))))))))))

(defn- run-tool! [{:keys [state config] :as hub} session-id {tool-name :name :keys [arguments]}]
  (let [started (js/Date.now)
        roots ((:roots config))
        agent-label (or (some-> (:http @state) mcp-http/roster-of (get session-id) :name) "An agent")
        logged! (fn [outcome]
                  (log! hub (str agent-label ": " (string/join " " (remove nil? [tool-name (described-target roots arguments)]))
                                 ", " outcome " in " (- (js/Date.now) started) " ms")))]
    (-> (task/resolved nil)
        (task/then (fn [_]
                     (cond
                       (cloud-tools/tool? tool-name) (run-cloud-tool! hub session-id tool-name arguments)
                       (contains? tools/cursor-tools tool-name) (run-cursor-tool! hub session-id roots tool-name arguments)
                       :else (run-wavescope-tool! hub session-id roots tool-name arguments))))
        (task/then (fn [result]
                     (logged! (if (get result "isError") "failed" "answered"))
                     result))
        (task/recover (fn [error]
                        (logged! (str "failed (" (task/error-text error) ")"))
                        (mcp/failed-result (task/error-text error)))))))

(defn- note-arrivals!
  "Agents that leave show as disconnected for a moment."
  [{:keys [state] :as hub} sessions]
  (let [now (js/Date.now)
        present (into {}
                      (keep (fn [[session-id session]]
                              (when (roster/present? session now) [session-id session])))
                      sessions)
        statuses (update-vals present #(roster/status % now))
        before (:present @state {})
        arrived (remove #(contains? before (key %)) present)
        carried-over (into {} (for [[session-id {:keys [supersedes]}] arrived
                                    old-id supersedes]
                                [old-id session-id]))
        left (remove #(or (contains? present (key %)) (contains? carried-over (key %))) before)]
    (doseq [[_session-id {agent-label :name :keys [client client-version protocol-version]}] arrived]
      (log! hub (str agent-label " connected"
                     (when client (str " as " client (when client-version (str " " client-version))))
                     ", speaking MCP " protocol-version)))
    (doseq [[_session-id {agent-label :name}] left]
      (log! hub (str agent-label " left")))
    (swap! state assoc :present present)
    (swap! state update :presence
           (fn [current]
             (as-> current revised
               (reduce (fn [so-far [old-id new-id]] (presence/succeeded so-far old-id new-id)) revised carried-over)
               (reduce (fn [so-far [session-id _session]] (presence/arrived so-far (agent-of hub session-id) now)) revised arrived)
               (reduce (fn [so-far [session-id _session]] (presence/departed so-far session-id now)) revised left))))
    (when (seq left)
      (let [after-showing-milliseconds (+ presence/shown-after-leaving 100)]
        (js/setTimeout #(expire-presence! hub true) after-showing-milliseconds)))
    (when (or (seq arrived) (seq left) (not= statuses (:statuses @state)))
      (swap! state assoc :statuses statuses)
      (expire-presence! hub true))))

;; Running

(defn url
  "127.0.0.1 even when the hub listens on every interface."
  [{:keys [address port]}]
  (let [url-host (cond
                   (contains? #{"0.0.0.0" "::" ""} address) "127.0.0.1"
                   (string/includes? address ":") (str "[" address "]")
                   :else address)]
    (str "http://" url-host ":" port endpoint)))

(defn start!
  "Resolves to the hub, or rejects with the error, EADDRINUSE when the port
  is taken. :port 0 takes any."
  [{:keys [address port token version on-agents] :as config}]
  (let [state (atom {:presence presence/empty-presence})
        hub {:state state :config config}
        ;; Reads fade within minutes, so half a minute is often enough.
        expiry-interval-milliseconds 30000]
    (-> (mcp-http/start! {:address address
                          :port port
                          :token token
                          :endpoint endpoint
                          :describe (fn []
                                      (let [level (reporting hub)]
                                        {:info {"name" "codecloud" "title" "CodeCloud" "version" version}
                                         :instructions (tools/instructions level (wish hub :show-tests?))
                                         :tools (into (cloud-tools/listed-tools level)
                                                      (tools/listed-wavescope-tools (wavescope-bands hub)))}))
                          :run-tool (fn [session-id call] (run-tool! hub session-id call))
                          :on-change (fn [sessions]
                                       (note-arrivals! hub sessions)
                                       (when on-agents
                                         (on-agents (present-agents hub))))})
        (task/then (fn [http-server]
                     (swap! state assoc
                            :http http-server
                            :expiry-timer (js/setInterval #(expire-presence! hub false) expiry-interval-milliseconds))
                     (assoc hub :address address :port (:port http-server)))))))

(defn tools-changed!
  "Agents list the tools again. New instructions only reach those that
  connect later."
  [{:keys [state]}]
  (when-let [http-server (:http @state)]
    (mcp-http/notify-all! http-server "notifications/tools/list_changed" nil)))

(defn set-token!
  "Agents holding the old one are refused."
  [{:keys [state]} token]
  (mcp-http/set-token! (:http @state) token))

(defn stop!
  "Resolves once the server closed."
  [{:keys [state]}]
  (swap! state assoc :stopping? true)
  (some-> (:expiry-timer @state) js/clearInterval)
  (when-let [starting (:wavescope @state)]
    (-> starting
        (task/then mcp-stdio/stop!)
        (task/recover (fn [_error] nil))))
  (if-let [http-server (:http @state)]
    (mcp-http/stop! http-server)
    (task/resolved nil)))
