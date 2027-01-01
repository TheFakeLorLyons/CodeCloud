(ns codecloud.assistant.runner-test
  "Runs questions against stand-in providers and tools."
  (:require [cljs.test :refer [async deftest is testing]]
            [codecloud.assistant.conversation :as conversation]
            [codecloud.assistant.providers :as providers]
            [codecloud.assistant.runner :as runner]
            [codecloud.assistant.stand-ins :as stand-ins]))

(defn- provider-at [port kind]
  {:kind kind
   :base-url (case kind
               :anthropic (str "http://127.0.0.1:" port "/anthropic")
               :openai-chat (str "http://127.0.0.1:" port "/openai"))})

(defn- deepseek-at [port]
  {:kind :openai-chat :base-url (str "http://127.0.0.1:" port "/deepseek")})

(def ^:private tools
  [{:name "cloud_overview" :description "The codebase's shape" :schema {"type" "object"}}])

(defn- question-run
  "Resolves to {:conversation :tool-calls :usages}, stopped after
  `stop-after` changes when given. Goes on with `before` when given."
  [provider api-key model question stop-after & [before]]
  (let [held (atom (or before conversation/empty-conversation))
        changes (atom 0)
        on-change (fn [_] (swap! changes inc))
        tool-calls (atom [])
        usages (atom [])]
    (on-change (swap! held conversation/asked question))
    (.then (runner/answer!
            {:conversation held
             :on-change on-change
             :ask! (fn [turns]
                     (.then (runner/stream-reply! provider
                                                  (providers/reply-request provider api-key model
                                                                           {:system "Answer from the tools." :turns turns :tools tools
                                                                            :max-tokens conversation/reply-token-cap})
                                                  nil)
                            (fn [reply] (swap! usages conj (:usage reply)) reply)))
             :run-tool! (fn [tool-name input]
                          (swap! tool-calls conj [tool-name input])
                          (js/Promise.resolve {"content" [{"type" "text" "text" "orchard: 17 pages in 17 files\nMore lines."}]}))
             :stopped? #(and stop-after (>= @changes stop-after))})
           (fn [_] {:conversation @held :tool-calls @tool-calls :usages @usages}))))

(deftest questions-go-through-tools-with-either-kind-of-provider
  (async done
    (let [stand-in (atom nil)]
      (-> (stand-ins/start!)
          (.then (fn [started]
                   (reset! stand-in started)
                   (question-run (provider-at (:port started) :anthropic) stand-ins/test-key "claude-test-large" "How big is this?" nil)))
          (.then (fn [{:keys [conversation tool-calls usages]}]
                   (testing "Anthropic"
                     (is (= "The overview says: orchard: 17 pages in 17 files" (:said conversation)))
                     (is (= [["cloud_overview" {"limit" 3}]] tool-calls) "the tool runs with the arguments streamed in pieces")
                     (is (= [:user :assistant :tool :assistant] (map :role (:turns conversation))))
                     (let [{:keys [headers body]} (last @(:requests @stand-in))]
                       (is (= "test-key" (get headers "x-api-key")))
                       (is (= [{"type" "tool_result" "tool_use_id" "toolu_1" "content" "orchard: 17 pages in 17 files\nMore lines."}]
                              (get-in body ["messages" 2 "content"]))
                           "the tool's answer goes back under the tool use's id")
                       (is (= {"type" "ephemeral"} (get body "cache_control")) "each request asks for the conversation to be cached"))
                     (is (= [[600 0] [0 600]] (map (juxt #(get % "cache_creation_input_tokens") #(get % "cache_read_input_tokens")) usages))
                         "the first turn is written to the cache and the next reads it back"))
                   (question-run (provider-at (:port @stand-in) :openai-chat) stand-ins/test-key "test-chat" "How big is this?" nil)))
          (.then (fn [{:keys [conversation tool-calls]}]
                   (testing "OpenAI's chat completions"
                     (is (= ["Let me look." "The overview says: orchard: 17 pages in 17 files"]
                            (map :text (filter #(= :assistant (:role %)) (:turns conversation)))))
                     (is (= [["cloud_overview" {"limit" 3}]] tool-calls))
                     (let [{:keys [body]} (last @(:requests @stand-in))]
                       (is (= {"role" "tool" "tool_call_id" "call_1" "content" "orchard: 17 pages in 17 files\nMore lines."}
                              (last (get body "messages"))))
                       (is (= "{\"limit\": 3}" (get-in body ["messages" 2 "tool_calls" 0 "function" "arguments"]))
                           "the arguments go back as streamed")))
                   (question-run (deepseek-at (:port @stand-in)) stand-ins/test-key "deepseek-flash" "How big is this?" nil)))
          (.then (fn [{:keys [conversation]}]
                   (question-run (deepseek-at (:port @stand-in)) stand-ins/test-key "deepseek-flash" "And now?" nil conversation)))
          (.then (fn [{:keys [conversation]}]
                   (testing "DeepSeek"
                     (is (= "The overview says: orchard: 17 pages in 17 files" (:said conversation)) "takes a second question")
                     (is (= [nil nil "Hm, message 2." nil "Hm, message 4." nil]
                            (map #(get % "reasoning_content") (get-in (last @(:requests @stand-in)) [:body "messages"])))
                         "with the reasoning of every reply before it"))
                   (question-run (provider-at (:port @stand-in) :openai-chat) "wrong-key" "test-chat" "Hello?" nil)))
          (.then (fn [{:keys [conversation]}]
                   (is (= "The provider answered 401, refusing the key: Incorrect API key provided" (:said conversation))
                       "a refused key says so in the pane")
                   (question-run (provider-at (:port @stand-in) :anthropic) stand-ins/test-key "claude-test-large" "Stop soon." 2)))
          (.then (fn [{:keys [conversation]}]
                   (is (= "Stopped." (:said conversation)) "the person stops a question")
                   (is (= :tool (:role (last (:turns conversation)))) "every tool call it made still has an answer")
                   (js/Promise.all #js [(runner/list-models! (provider-at (:port @stand-in) :anthropic) stand-ins/test-key)
                                        (runner/list-models! (provider-at (:port @stand-in) :openai-chat) stand-ins/test-key)])))
          (.then (fn [^js lists]
                   (is (= [{:id "claude-test-large" :label "Claude Test Large"} {:id "claude-test-small" :label "Claude Test Small"}]
                          (aget lists 0)))
                   (is (= ["test-chat" "test-mini"] (map :id (aget lists 1))) "an embedding model is no chat model")
                   (runner/list-models! {:kind :openai-chat :base-url "http://127.0.0.1:9/v1"} nil)))
          (.then (fn [_] (is false "an unreachable server should fail")))
          (.catch (fn [^js error]
                    (is (re-find #"^CodeCloud could not reach http://127\.0\.0\.1:9/v1/models" (.-message error)) (.-message error))))
          (.finally (fn []
                      (if-let [running @stand-in]
                        (.finally (stand-ins/stop! running) done)
                        (done))))))))

(defn- answers-run
  "Resolves to {:conversation :tool-calls} once a question got the `replies`,
  one for each round."
  [replies]
  (let [held (atom (conversation/asked conversation/empty-conversation "How big is this?"))
        waiting (atom replies)
        tool-calls (atom [])]
    (.then (runner/answer! {:conversation held
                            :on-change (fn [_])
                            :ask! (fn [_turns]
                                    (let [[[reply]] (swap-vals! waiting rest)]
                                      (js/Promise.resolve reply)))
                            :run-tool! (fn [tool-name input]
                                         (swap! tool-calls conj [tool-name input])
                                         (js/Promise.resolve {"content" [{"type" "text" "text" "17 pages"}]}))
                            :stopped? (constantly false)})
           (fn [_] {:conversation @held :tool-calls @tool-calls}))))

(deftest every-tool-call-that-is-kept-has-an-answer
  (let [call-with (fn [input-json] {:id "call_1" :name "cloud_overview" :input-json input-json})]
    (async done
      (-> (answers-run [{:text "Let me look." :tool-calls [(call-with "{\"limit\"")] :error "Overloaded"}])
          (.then (fn [{:keys [conversation tool-calls]}]
                   (testing "a reply that failed midway"
                     (is (= "Overloaded" (:said conversation)))
                     (is (= [] tool-calls))
                     (is (= [[:user nil] [:assistant []]] (map (juxt :role :tool-calls) (:turns conversation)))
                         "no provider takes a call without an answer"))
                   (answers-run [{:text "" :tool-calls [(call-with "{\"limit\": 3, \"fol")]}
                                 {:text "It has 17 pages." :tool-calls []}])))
          (.then (fn [{:keys [conversation tool-calls]}]
                   (testing "a call that the end of the reply cut off"
                     (is (= [] tool-calls) "never runs")
                     (let [[_ {[call] :tool-calls} {[result] :results}] (:turns conversation)]
                       (is (= "{}" (:input-json call)) "goes back as something that can be read")
                       (is (= ["call_1" true] ((juxt :id :error?) result)))
                       (is (re-find #"^This did not run" (:text result))))
                     (is (= "It has 17 pages." (:said conversation)) "and the model goes on"))
                   (answers-run [{:text "" :tool-calls [(call-with "null")]} {:text "Done." :tool-calls []}])))
          (.then (fn [{:keys [tool-calls]}]
                   (is (= [["cloud_overview" {}]] tool-calls) "a call without input runs")))
          (.catch (fn [error] (is (nil? error))))
          (.finally done)))))
