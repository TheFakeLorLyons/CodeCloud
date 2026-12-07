(ns codecloud.e2e.agent
  "An MCP client that reaches the hub as Claude Code does and calls the
  cloud's tools."
  (:require ["fs" :as fs]
            ["http" :as http]
            [clojure.string :as string]
            [promesa.core :as p]))

(defn registration
  "{:url :token} the stand-in for claude kept when CodeCloud registered
  the hub, or nil."
  [config-file]
  (when (and config-file (fs/existsSync config-file))
    (js->clj (js/JSON.parse (fs/readFileSync config-file "utf8")) :keywordize-keys true)))

(defn- headers [{:keys [token session-id]} accept]
  (clj->js (cond-> {"Content-Type" "application/json"
                    "Accept" accept
                    "Authorization" (str "Bearer " token)}
             session-id (assoc "Mcp-Session-Id" session-id))))

(defn- read-reply
  "The JSON-RPC message in a reply sent as JSON or as an event stream."
  [text]
  (let [payload (or (some #(when (string/starts-with? % "data:") (string/trim (subs % 5))) (string/split-lines text))
                    text)]
    (when-not (string/blank? payload)
      (js->clj (js/JSON.parse payload) :keywordize-keys true))))

(defn- post! [session message]
  (p/let [response (js/fetch (:url session) #js {:method "POST"
                                                 :headers (headers session "application/json, text/event-stream")
                                                 :body (js/JSON.stringify (clj->js message))})
          text (.text response)]
    {:status (.-status response)
     :session-id (.get (.-headers response) "mcp-session-id")
     :reply (read-reply text)}))

(defn- listen! [{:keys [url] :as session}]
  (let [request (http/request url #js {:method "GET" :headers (headers session "text/event-stream")}
                              (fn [response] (.resume response)))]
    (.on request "error" (fn [_error] nil))
    (.end request)
    request))

(defn connect!
  "Opens a session with the hub as `client-name`, resolving to the session
  to call tools with."
  ([registered] (connect! registered "claude-code"))
  ([{:keys [url token]} client-name]
   (p/let [{:keys [session-id status]} (post! {:url url :token token}
                                              {:jsonrpc "2.0" :id 1 :method "initialize"
                                               :params {:protocolVersion "2025-03-26" :capabilities {}
                                                        :clientInfo {:name client-name :version "stand-in"}}})
           _ (when-not session-id (throw (js/Error. (str "the hub refused the session, status " status))))
           session {:url url :token token :session-id session-id :next-id (atom 2)}
           _ (post! session {:jsonrpc "2.0" :method "notifications/initialized"})]
     (assoc session :stream (listen! session)))))

(defn call-tool!
  "Calls one of the cloud's tools, resolving to the text it answered."
  [session tool-name arguments]
  (p/let [id (swap! (:next-id session) inc)
          {:keys [reply]} (post! session {:jsonrpc "2.0" :id id :method "tools/call"
                                          :params {:name tool-name :arguments arguments}})]
    (string/join "\n" (keep :text (get-in reply [:result :content])))))

(defn close!
  "Ends the session as a quitting agent does."
  [{:keys [^js stream] :as session}]
  (when stream (.destroy stream))
  (.catch (js/fetch (:url session) #js {:method "DELETE" :headers (headers session "application/json")})
          (constantly nil)))
