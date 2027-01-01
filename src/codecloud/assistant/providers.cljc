(ns codecloud.assistant.providers
  "Requests to model providers and how to read their answers, for
  Anthropic's Messages API and OpenAI-style chat completions. JSON has
  string keys."
  (:require [clojure.string :as string]))

(def presets
  "In menu order. :key says whether one is needed, optional, or not used.
  Without a :base-url the person is asked for it."
  [{:preset :anthropic :kind :anthropic :label "Anthropic" :base-url "https://api.anthropic.com" :key :required}
   {:preset :openai :kind :openai-chat :label "OpenAI" :base-url "https://api.openai.com/v1" :key :required}
   {:preset :openrouter :kind :openai-chat :label "OpenRouter" :base-url "https://openrouter.ai/api/v1" :key :required}
   {:preset :ollama :kind :openai-chat :label "Ollama on this computer" :base-url "http://localhost:11434/v1" :key :none}
   {:preset :lm-studio :kind :openai-chat :label "LM Studio on this computer" :base-url "http://localhost:1234/v1" :key :none}
   {:preset :custom :kind :openai-chat :label "Another OpenAI-compatible server" :key :optional}])

(def ^:private anthropic-version
  "Of the Messages API."
  "2023-06-01")

(defn- without-trailing-slashes [url]
  (string/replace (str url) #"/+$" ""))

(defn- headers-for [kind api-key]
  (case kind
    :anthropic (cond-> {"anthropic-version" anthropic-version "content-type" "application/json"}
                 (seq api-key) (assoc "x-api-key" api-key))
    :openai-chat (cond-> {"content-type" "application/json"}
                   (seq api-key) (assoc "authorization" (str "Bearer " api-key)))))

;; Models

(defn models-request
  "{:method :url :headers}."
  [{:keys [kind base-url]} api-key]
  (let [most-listed 100]
    {:method "GET"
     :url (case kind
            :anthropic (str (without-trailing-slashes base-url) "/v1/models?limit=" most-listed)
            :openai-chat (str (without-trailing-slashes base-url) "/models"))
     :headers (headers-for kind api-key)}))

(def ^:private other-than-chat
  "Ids in an OpenAI-style list that can't hold a conversation."
  #"(?i)embed|whisper|tts|transcribe|dall-e|moderation|image")

(defn model-list
  "[{:id :label}], Anthropic's in its order, others by name."
  [{:keys [kind]} answer]
  (let [listed (filter #(string? (get % "id")) (get answer "data"))]
    (case kind
      :anthropic (mapv (fn [model] {:id (get model "id") :label (or (not-empty (get model "display_name")) (get model "id"))})
                       listed)
      :openai-chat (->> listed
                        (remove #(re-find other-than-chat (get % "id")))
                        (map (fn [model] {:id (get model "id") :label (or (not-empty (get model "name")) (get model "id"))}))
                        (sort-by (comp string/lower-case :label))
                        vec))))

;; Turns

(defn- anthropic-messages
  "Tool results go in a user message. An empty assistant turn is left out,
  and so is text of spaces alone, which Anthropic refuses."
  [{:keys [role text tool-calls results]}]
  (case role
    :user [{"role" "user" "content" text}]
    :assistant (let [content (vec (concat (when-not (string/blank? text) [{"type" "text" "text" text}])
                                          (for [{:keys [id input] tool-name :name} tool-calls]
                                            {"type" "tool_use" "id" id "name" tool-name "input" (or input {})})))]
                 (if (seq content) [{"role" "assistant" "content" content}] []))
    :tool [{"role" "user"
            "content" (vec (for [{:keys [id text error?]} results]
                             (cond-> {"type" "tool_result" "tool_use_id" id "content" text}
                               error? (assoc "is_error" true))))}]))

(defn- openai-messages
  "Each tool result is a message of its own."
  [{:keys [role text reasoning tool-calls results]}]
  (case role
    :user [{"role" "user" "content" text}]
    :assistant (if (or (seq text) (seq tool-calls))
                 [(cond-> {"role" "assistant" "content" (not-empty text)}
                    reasoning (assoc "reasoning_content" reasoning)
                    (seq tool-calls) (assoc "tool_calls" (vec (for [{:keys [id input-json] tool-name :name} tool-calls]
                                                                {"id" id
                                                                 "type" "function"
                                                                 "function" {"name" tool-name "arguments" (or input-json "{}")}}))))]
                 [])
    :tool (vec (for [{:keys [id text]} results]
                 {"role" "tool" "tool_call_id" id "content" text}))))

(defn reply-request
  "{:method :url :headers :body}. `cache-lifetime` is 5m or 1h, for Anthropic."
  [{:keys [kind base-url]} api-key model {:keys [system turns tools max-tokens cache-lifetime]}]
  (case kind
    :anthropic
    {:method "POST"
     :url (str (without-trailing-slashes base-url) "/v1/messages")
     :headers (headers-for kind api-key)
     :body (cond-> {"model" model
                    "max_tokens" max-tokens
                    "system" system
                    "messages" (into [] (mapcat anthropic-messages) turns)
                    "stream" true
                    "cache_control" (cond-> {"type" "ephemeral"} (= "1h" cache-lifetime) (assoc "ttl" "1h"))}
             (seq tools) (assoc "tools" (mapv (fn [{:keys [description schema] tool-name :name}]
                                                {"name" tool-name "description" description "input_schema" schema})
                                              tools)))}

    :openai-chat
    {:method "POST"
     :url (str (without-trailing-slashes base-url) "/chat/completions")
     :headers (headers-for kind api-key)
     :body (cond-> {"model" model
                    "messages" (into [{"role" "system" "content" system}] (mapcat openai-messages) turns)
                    "stream" true}
             (seq tools) (assoc "tools" (mapv (fn [{:keys [description schema] tool-name :name}]
                                                {"type" "function"
                                                 "function" {"name" tool-name "description" description "parameters" schema}})
                                              tools)))}))

;; Streamed replies

(defn- event-of
  "{:event :data}, or nil without data."
  [block]
  (let [{:keys [event data]} (reduce (fn [found line]
                                       (cond
                                         (string/starts-with? line "data:") (update found :data conj (string/replace-first (subs line 5) #"^ " ""))
                                         (string/starts-with? line "event:") (assoc found :event (string/trim (subs line 6)))
                                         :else found))
                                     {:event nil :data []}
                                     (string/split-lines block))]
    (when (seq data)
      {:event event :data (string/join "\n" data)})))

(defn sse-events
  "[events rest], `rest` going before the next chunk."
  [text]
  (let [parts (string/split (string/replace text "\r\n" "\n") #"\n\n" -1)]
    [(into [] (keep event-of) (butlast parts)) (last parts)]))

(def empty-reply
  "Tool calls are kept by index while they arrive."
  {:text "" :calls {} :stop nil :error nil :usage nil})

(defn- text-block-started
  "A blank line parts it from text that ends mid-line."
  [text opening]
  (str (if (and (seq text) (not (re-find #"\s$" text))) (str text "\n\n") text) opening))

(defn anthropic-event [reply data]
  (let [index (get data "index")]
    (case (get data "type")
      "message_start" (assoc reply :usage (get-in data ["message" "usage"]))
      "content_block_start" (let [block (get data "content_block")]
                              (case (get block "type")
                                "tool_use" (assoc-in reply [:calls index] {:id (get block "id") :name (get block "name") :input-json ""})
                                "text" (update reply :text text-block-started (get block "text" ""))
                                reply))
      "content_block_delta" (let [delta (get data "delta")]
                              (case (get delta "type")
                                "text_delta" (update reply :text str (get delta "text"))
                                "input_json_delta" (update-in reply [:calls index :input-json] str (get delta "partial_json"))
                                reply))
      "message_delta" (cond-> reply
                        (get-in data ["delta" "stop_reason"]) (assoc :stop (get-in data ["delta" "stop_reason"]))
                        (map? (get data "usage")) (update :usage merge (get data "usage")))
      "error" (assoc reply :error (or (get-in data ["error" "message"]) "The provider reported an error."))
      reply)))

(defn- with-reasoning
  "Adds what a message, or a piece of one, has of the model's reasoning.
  DeepSeek refuses a request with tools unless every earlier reply brings
  its own back. OpenRouter gives it as `reasoning_details`, and takes it back
  under DeepSeek's name. What is signed could only go back whole, so it
  stays out."
  [reply {content "reasoning_content" details "reasoning_details"}]
  (let [text (cond
               (string? content) content
               (seq details) (string/join (map #(get % "text") details)))
        plain? #(and (= "reasoning.text" (get % "type")) (nil? (get % "signature")))]
    (cond-> reply
      text (update :reasoning str text)
      (not-every? plain? details) (assoc :signed? true))))

(defn openai-chunk
  "Tool calls come in pieces by index, the first with the call's id and name."
  [reply data]
  (if-let [problem (get data "error")]
    (assoc reply :error (or (when (map? problem) (get problem "message")) (str problem)))
    (let [choice (first (get data "choices"))
          delta (get choice "delta")
          content (get delta "content")
          finish (get choice "finish_reason")]
      (cond-> (reduce (fn [so-far {call-index "index" call-id "id" {call-name "name" arguments "arguments"} "function"}]
                        (let [index (or call-index 0)]
                          (update-in so-far [:calls index]
                                     (fn [call]
                                       (cond-> (merge {:id nil :name nil :input-json ""} call)
                                         call-id (assoc :id call-id)
                                         call-name (assoc :name call-name)
                                         arguments (update :input-json str arguments))))))
                      (with-reasoning reply delta)
                      (get delta "tool_calls"))
        (string? content) (update :text str content)
        finish (assoc :stop finish)))))

(defn- reasoning-to-keep [{:keys [reasoning signed?]}]
  (when (and reasoning (not signed?))
    {:reasoning reasoning}))

(defn completed
  "{:text :tool-calls :stop :error :usage}, a call being {:id :name
  :input-json}, and the :reasoning that has to go back with it."
  [{:keys [text calls stop error usage] :as reply}]
  (merge {:text text
          :tool-calls (vec (for [[index {:keys [id input-json] tool-name :name}] (sort-by key calls)
                                 :when (seq tool-name)]
                             {:id (or id (str "call-" index))
                              :name tool-name
                              :input-json (if (string/blank? input-json) "{}" input-json)}))
          :stop stop
          :error error
          :usage usage}
         (reasoning-to-keep reply)))

(defn whole-reply
  "For servers that don't stream. As `completed`, but an Anthropic call has
  its :input parsed."
  [kind body]
  (case kind
    :anthropic (let [content (get body "content")]
                 {:text (string/join "\n\n" (keep #(when (= "text" (get % "type")) (get % "text")) content))
                  :tool-calls (vec (for [block content
                                         :when (= "tool_use" (get block "type"))]
                                     {:id (get block "id") :name (get block "name") :input (or (get block "input") {})}))
                  :stop (get body "stop_reason")
                  :error nil
                  :usage (get body "usage")})
    :openai-chat (let [{message "message" finish "finish_reason"} (first (get body "choices"))]
                   (merge {:text (or (get message "content") "")
                           :tool-calls (vec (map-indexed (fn [index {call-id "id" {call-name "name" arguments "arguments"} "function"}]
                                                           {:id (or call-id (str "call-" index))
                                                            :name call-name
                                                            :input-json (if (string/blank? arguments) "{}" arguments)})
                                                         (get message "tool_calls")))
                           :stop finish
                           :error (some-> (get body "error") (get "message"))}
                          (reasoning-to-keep (with-reasoning {} message))))))

(defn usage-words
  "For the log, or nil."
  [usage]
  (when (map? usage)
    (let [tokens #(or (get usage %) 0)]
      (str (tokens "cache_read_input_tokens") " input tokens read from the cache, "
           (tokens "cache_creation_input_tokens") " written to it, "
           (tokens "input_tokens") " uncached, and "
           (tokens "output_tokens") " out"))))

(defn error-message
  "The status, and the message in `body` when there is one."
  [status body]
  (let [detail (cond
                 (string? (get-in body ["error" "message"])) (get-in body ["error" "message"])
                 (string? (get body "error")) (get body "error")
                 (string? (get body "message")) (get body "message"))]
    (str "The provider answered " status
         (case status
           401 ", refusing the key"
           403 ", refusing the request"
           404 ", finding nothing there"
           429 ", asking to slow down"
           nil)
         (if detail (str ": " detail) "."))))
