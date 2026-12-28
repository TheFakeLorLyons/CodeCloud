(ns codecloud.agents.mcp
  "The Model Context Protocol, over JSON-RPC 2.0. Messages are maps with
  string keys.")

(def supported-versions
  "Newest first. A client asking for another is offered the newest."
  ["2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"])

(def ^:private error-codes
  "JSON-RPC's. -32000 is the first it leaves to servers, for refusals."
  {:parse-error -32700
   :invalid-request -32600
   :method-not-found -32601
   :invalid-params -32602
   :internal-error -32603
   :refused -32000})

(defn supported-version? [version]
  (boolean (some #{version} supported-versions)))

(defn negotiated-version [requested]
  (if (supported-version? requested) requested (first supported-versions)))

;; Messages

(defn- valid-id? [id]
  (or (string? id) (number? id)))

(defn message-kind
  ":request, :notification, :response, or :invalid."
  [message]
  (let [has-id? (and (map? message) (contains? message "id"))]
    (cond
      (not (and (map? message) (= "2.0" (get message "jsonrpc")))) :invalid
      (string? (get message "method")) (cond
                                         (not has-id?) :notification
                                         (valid-id? (get message "id")) :request
                                         :else :invalid)
      (and has-id? (or (contains? message "result") (contains? message "error"))) :response
      :else :invalid)))

(defn request [id method params]
  (cond-> {"jsonrpc" "2.0" "id" id "method" method}
    (some? params) (assoc "params" params)))

(defn notification [method params]
  (cond-> {"jsonrpc" "2.0" "method" method}
    (some? params) (assoc "params" params)))

(defn result-response [id result]
  {"jsonrpc" "2.0" "id" id "result" result})

(defn error-response
  "`id` is nil when the request had none."
  [id error-key text]
  {"jsonrpc" "2.0" "id" id "error" {"code" (get error-codes error-key) "message" text}})

;; Tool results

(defn text-result [text]
  {"content" [{"type" "text" "text" text}]})

(defn failed-result
  "Agents can read and act on this, as they can't on a protocol error."
  [text]
  {"content" [{"type" "text" "text" text}] "isError" true})

;; Routing

(defn- initialize-result [requested-version server-info instructions]
  (cond-> {"protocolVersion" (negotiated-version requested-version)
           "capabilities" {"tools" {"listChanged" true}}
           "serverInfo" server-info}
    instructions (assoc "instructions" instructions)))

(defn- listed? [tools tool-name]
  (boolean (some #(= tool-name (get % "name")) tools)))

(defn- route-request [{:keys [info instructions tools]} {id "id" method "method" params "params"}]
  (cond
    (and (some? params) (not (map? params)))
    {:reply (error-response id :invalid-params "Parameters must be an object")}

    (= "initialize" method)
    {:reply (result-response id (initialize-result (get params "protocolVersion") info instructions))
     :opened {:client (get params "clientInfo")
              :version (negotiated-version (get params "protocolVersion"))}}

    (= "ping" method)
    {:reply (result-response id {})}

    (= "tools/list" method)
    {:reply (result-response id {"tools" tools})}

    (= "tools/call" method)
    (let [tool-name (get params "name")
          arguments (or (get params "arguments") {})]
      (cond
        (not (listed? tools tool-name)) {:reply (error-response id :invalid-params (str "No tool is called " tool-name))}
        (not (map? arguments)) {:reply (error-response id :invalid-params "Tool arguments must be an object")}
        :else {:call {:id id :name tool-name :arguments arguments}}))

    :else
    {:reply (error-response id :method-not-found (str "The hub does not handle " method))}))

(defn route
  "What to do with a message: a :reply to send, a tool :call to run, an
  :opened session, the :notified method, or nothing."
  [server message]
  (case (message-kind message)
    :request (route-request server message)
    :notification {:notified (get message "method")}
    :response {}
    :invalid {:reply (error-response (let [id (when (map? message) (get message "id"))]
                                       (when (valid-id? id) id))
                                     :invalid-request
                                     "Not a JSON-RPC 2.0 message")}))
