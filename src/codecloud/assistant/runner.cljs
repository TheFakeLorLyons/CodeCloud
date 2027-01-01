(ns codecloud.assistant.runner
  "Runs a question through a model and the hub's tools, over HTTP.
  codecloud.vscode.assistant-host gives it the provider, key, and hub."
  (:require [codecloud.assistant.conversation :as conversation]
            [codecloud.assistant.providers :as providers]
            [codecloud.io.task :as task]))

(defn- parsed-json
  "`otherwise` for what can't be read, nil without it."
  ([text] (parsed-json text nil))
  ([text otherwise]
   (try
     (js->clj (js/JSON.parse text))
     (catch :default _error otherwise))))

(defn- fetch!
  "Rejects with the provider's own words."
  [{:keys [method url headers body]} signal]
  (-> (js/fetch url (clj->js (cond-> {:method method :headers headers}
                               body (assoc :body (js/JSON.stringify (clj->js body)))
                               signal (assoc :signal signal))))
      (task/recover (fn [^js error]
                      (task/rejected (if (= "AbortError" (.-name error))
                                       error
                                       (js/Error. (str "CodeCloud could not reach " url ": "
                                                       (or (some-> error .-cause .-message) (.-message error))))))))
      (task/then (fn [^js response]
                   (if (.-ok response)
                     response
                     (task/then (.text response)
                                (fn [text]
                                  (task/rejected (js/Error. (providers/error-message (.-status response) (parsed-json text)))))))))))

(defn list-models!
  "See codecloud.assistant.providers/model-list."
  [provider api-key]
  (-> (fetch! (providers/models-request provider api-key) nil)
      (task/then (fn [^js response] (.text response)))
      (task/then (fn [text] (providers/model-list provider (parsed-json text))))))

(defn- read-body! [^js response on-text]
  (let [^js reader (.getReader (.-body response))
        decoder (js/TextDecoder. "utf-8")]
    (letfn [(step []
              (task/then (.read reader)
                         (fn [^js received]
                           (if (.-done received)
                             (on-text (.decode decoder))
                             (do (on-text (.decode decoder (.-value received) #js {:stream true}))
                                 (step))))))]
      (step))))

(defn stream-reply!
  "Resolves to the whole reply. A server that doesn't stream is read whole."
  [{:keys [kind]} request signal]
  (task/then (fetch! request signal)
             (fn [^js response]
               (if-not (re-find #"event-stream" (or (.get (.-headers response) "content-type") ""))
                 (task/then (.text response) #(providers/whole-reply kind (parsed-json %)))
                 (let [fold (case kind :anthropic providers/anthropic-event :openai-chat providers/openai-chunk)
                       state (atom {:waiting "" :reply providers/empty-reply})]
                   (task/then (read-body! response
                                          (fn [text]
                                            (let [[events waiting] (providers/sse-events (str (:waiting @state) text))]
                                              (swap! state assoc :waiting waiting)
                                              (doseq [{:keys [data]} events
                                                      :when (not= "[DONE]" data)
                                                      :let [parsed (parsed-json data)]
                                                      :when (map? parsed)]
                                                (swap! state update :reply fold parsed)))))
                              (fn [_] (providers/completed (:reply @state)))))))))

(defn- with-input
  "Without :input when that can't be read, as when the reply was cut off in
  it. What goes back to the provider then reads as empty."
  [{:keys [input input-json] :as call}]
  (let [found (or input (parsed-json (or input-json "{}") :unreadable))]
    (if (= :unreadable found)
      (assoc call :input nil :input-json "{}")
      (assoc call
             :input (if (map? found) found {})
             :input-json (or input-json (js/JSON.stringify (clj->js found)))))))

(defn- result-text [result]
  (let [texts (keep #(when (= "text" (get % "type")) (get % "text")) (get result "content"))]
    (if (seq texts) (apply str (interpose "\n" texts)) "The tool answered with nothing.")))

(defn answer!
  "Until the model answers without a tool call, the person stops it, or
  most-rounds pass."
  [{:keys [conversation on-change ask! run-tool! stopped?]}]
  (let [revise! (fn [change & arguments]
                  (on-change (apply swap! conversation change arguments)))]
    (letfn [(run-call! [{:keys [id input] tool-name :name}]
              (task/then (cond
                           (stopped?) (task/resolved {:text "The person stopped the question before this ran." :error? true})
                           (nil? input) (task/resolved {:text (str "This did not run, since its input could not be read. Your reply "
                                                                   "was probably cut off for its length, so send less at a time.")
                                                        :error? true})
                           :else (-> (run-tool! tool-name input)
                                     (task/then (fn [result] {:text (result-text result) :error? (true? (get result "isError"))}))
                                     (task/recover (fn [error] {:text (str "The tool failed: " (task/error-text error)) :error? true}))))
                         (fn [outcome]
                           (-> outcome
                               (update :text conversation/clipped-result)
                               (assoc :id id :name tool-name)))))
            (run-calls! [calls]
              (task/then
               ;; One after another.
               (reduce (fn [so-far call]
                         (task/then so-far (fn [results] (task/then (run-call! call) #(conj results %)))))
                       (task/resolved [])
                       calls)
               (fn [results] (revise! conversation/tools-answered results))))
            (round! [round]
              (cond
                (stopped?) (revise! conversation/noted "Stopped.")
                (> round conversation/most-rounds)
                (revise! conversation/noted (str "It stopped after " conversation/most-rounds
                                                 " rounds of tools. Ask again to let it go on."))
                :else
                (-> (ask! (:turns @conversation))
                    (task/then (fn [reply]
                                 ;; A call has to be answered, and none of a reply that
                                 ;; failed midway is.
                                 (let [calls (if (:error reply) [] (mapv with-input (:tool-calls reply)))]
                                   (revise! conversation/replied (assoc reply :tool-calls calls))
                                   (cond
                                     (:error reply) (revise! conversation/noted (:error reply))
                                     (empty? calls) nil
                                     :else (task/then (run-calls! calls) (fn [_] (round! (inc round))))))))
                    (task/recover (fn [^js error]
                                    (revise! conversation/noted (if (or (stopped?) (= "AbortError" (.-name error)))
                                                                  "Stopped."
                                                                  (.-message error))))))))]
      (round! 1))))
