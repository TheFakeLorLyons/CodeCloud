(ns codecloud.vscode.assistant-host
  "A model of one's own that gives tours: the providers and their keys, the
  model picker, and each cloud's conversation with it."
  (:require [clojure.string :as string]
            [codecloud.agents.hub :as hub]
            [codecloud.agents.roster :as roster]
            [codecloud.agents.tools :as tools]
            [codecloud.assistant.conversation :as conversation]
            [codecloud.assistant.providers :as providers]
            [codecloud.assistant.runner :as runner]
            [codecloud.collections :as collections]
            [codecloud.io.mcp-client :as mcp-client]
            [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.api.secret-store :as secret-store]
            [codecloud.vscode.settings :as settings]))

(declare choose-model!)

(def ^:private providers-key "codecloud.assistant.providers")

(def ^:private choice-key "codecloud.assistant.model")

(defn- key-name
  "In the secret storage."
  [provider-id]
  (str "codecloud.assistant.key:" provider-id))

(defn create
  "Providers are {:id :kind :label :base-url}, and the model {:provider-id
  :model}. Both are remembered for every workspace."
  [global-state]
  (atom {:providers (vec (or (configuration/remembered global-state providers-key) []))
         :choice (configuration/remembered global-state choice-key)}))

(defn- save! [{:keys [global-state assistant-settings]} change]
  (let [{:keys [providers choice]} (swap! assistant-settings change)]
    (task/all [(configuration/remember! global-state providers-key providers)
               (configuration/remember! global-state choice-key choice)])))

(defn- chosen [{:keys [assistant-settings]}]
  (let [{:keys [providers choice]} @assistant-settings
        provider (some #(when (= (:provider-id choice) (:id %)) %) providers)]
    (when (and provider (seq (:model choice)))
      {:provider provider :model (:model choice)})))

;; Choosing a model

(defn- choose! [host provider model-id]
  (task/then (save! host #(assoc % :choice {:provider-id (:id provider) :model model-id}))
             (fn [_] (prompts/status-message! (str "Tours can ask " model-id " from " (:label provider) " now.") 4000))))

(defn- type-model! [host provider]
  (task/then (prompts/input-box {:title (str "A model from " (:label provider))
                                 :prompt "The model's name, as the provider knows it"
                                 :validate #(when (string/blank? %) "Type the model's name.")})
             (fn [model-id]
               (when (seq model-id) (choose! host provider (string/trim model-id))))))

(defn- address-problem [text]
  (when-not (re-find #"^https?://[^\s/]+" (string/trim (str text)))
    "The address starts with http:// or https://, as http://localhost:8080/v1."))

(defn- provider-label
  "The preset's name or the server's host, numbered when taken."
  [preset base-url taken]
  (let [named (if (= :custom (:preset preset))
                (or (second (re-find #"^https?://([^/]+)" base-url)) base-url)
                (:label preset))
        taken-labels (into #{} (map :label) taken)]
    (first (remove taken-labels (cons named (map #(str named " " %) (iterate inc 2)))))))

(defn- key-for!
  "Resolves to \"\" when none is needed or given, and nil when the person gives up."
  [preset]
  (if (= :none (:key preset))
    (task/resolved "")
    (prompts/input-box {:title (str (:label preset) " API key")
                        :prompt "VS Code's secret storage keeps the key, out of the settings and the repository."
                        :password? true
                        :validate (when (= :required (:key preset)) #(when (string/blank? %) "This provider needs a key."))})))

(defn- add-provider! [{:keys [secrets assistant-settings] :as host}]
  (task/then
   (prompts/choose "Add a provider" "Choose where the model runs"
                   (for [{key-need :key :keys [label base-url] :as preset} providers/presets]
                     {:label label
                      :description (or base-url "Its address next")
                      :detail (case key-need
                                :required "Needs an API key"
                                :optional "Takes an API key when the server asks for one"
                                "Needs no key")
                      :value preset}))
   (fn [preset]
     (when preset
       (task/then
        (if (:base-url preset)
          (task/resolved (:base-url preset))
          (prompts/input-box {:title (:label preset)
                              :prompt "The server's address, up to the API's version, as http://localhost:8080/v1"
                              :validate address-problem}))
        (fn [base-url]
          (when (seq base-url)
            (task/then
             (key-for! preset)
             (fn [api-key]
               (when (some? api-key)
                 (let [provider {:id (str (random-uuid))
                                 :kind (:kind preset)
                                 :label (provider-label preset (string/trim base-url) (:providers @assistant-settings))
                                 :base-url (string/trim base-url)}]
                   (-> (if (string/blank? api-key)
                         (task/resolved nil)
                         (secret-store/store-secret! secrets (key-name (:id provider)) (string/trim api-key)))
                       (task/then (fn [_] (save! host #(update % :providers conj provider))))
                       (task/then (fn [_] (choose-model! host)))))))))))))))

(defn- remove-provider! [{:keys [secrets assistant-settings] :as host}]
  (task/then
   (prompts/choose "Remove a provider" "Choose the provider to remove"
                   (for [{:keys [label base-url] :as provider} (:providers @assistant-settings)]
                     {:label label :description base-url :value provider}))
   (fn [provider]
     (when provider
       (-> (secret-store/delete-secret! secrets (key-name (:id provider)))
           (task/recover (fn [_error] nil))
           (task/then (fn [_]
                        (save! host (fn [settings]
                                      (cond-> (update settings :providers (fn [kept] (filterv #(not= (:id provider) (:id %)) kept)))
                                        (= (:id provider) (get-in settings [:choice :provider-id])) (assoc :choice nil)))))))))))

(defn- model-items [{:keys [secrets assistant-settings]}]
  (let [{:keys [providers choice]} @assistant-settings]
    (task/then
     (task/all (for [provider providers]
                 (-> (secret-store/secret secrets (key-name (:id provider)))
                     (task/then (fn [api-key] (runner/list-models! provider api-key)))
                     (task/then (fn [models] {:provider provider :models models}))
                     (task/recover (fn [error] {:provider provider :models [] :problem (task/error-text error)})))))
     (fn [listed]
       (concat
        (mapcat (fn [{:keys [provider models problem]}]
                  (concat [{:separator (:label provider)}]
                          (for [{:keys [id label]} models
                                :let [current? (and (= (:id provider) (:provider-id choice)) (= id (:model choice)))]]
                            {:label (str (when current? "$(check) ") id)
                             :description (when (not= label id) label)
                             :value [:model provider id]})
                          (when (or problem (empty? models))
                            [{:label "$(edit) Type a model's name"
                              :description (or problem "The provider listed no models")
                              :value [:type-model provider]}])))
                listed)
        [{:separator "Providers"}
         {:label "$(add) Add a provider" :description "Anthropic, OpenAI, OpenRouter, Ollama, LM Studio, or another server"
          :value [:add]}]
        (when (seq providers)
          [{:label "$(trash) Remove a provider" :value [:remove]}]))))))

(defn choose-model!
  "Also adds and removes providers."
  [{:keys [assistant-settings] :as host}]
  (if (empty? (:providers @assistant-settings))
    (add-provider! host)
    (task/then (prompts/choose-from "Choose a model for tours" "Choose a model, or add a provider" (model-items host))
               (fn [[action provider model-id]]
                 (case action
                   :model (choose! host provider model-id)
                   :type-model (type-model! host provider)
                   :add (add-provider! host)
                   :remove (remove-provider! host)
                   nil)))))

;; A cloud's conversation

(defn create-chat
  "`kept` is the conversation the cloud's last tab left, or nil."
  [kept]
  (atom {:conversation (or kept (atom conversation/empty-conversation))
         :run nil
         :next nil
         :controller nil
         :stopped? false
         :client nil
         :client-title nil}))

(defn conversation-of
  "An atom. The cloud's next tab takes it over."
  [chat]
  (:conversation @chat))

(defn- state-message [host chat]
  (let [{:keys [conversation run]} @chat]
    (protocol/message :host/assistant {:model (:model (chosen host))
                                       :running? (some? run)
                                       :said (:said @conversation)})))

(defn announce! [{:keys [host chat post!]}]
  (post! (state-message host chat)))

(defn- hub-client!
  "Resolves to {:client :tools}. Keeps its session while that answers, and
  shows in the cloud as the model."
  [{:keys [host chat]} model]
  (let [{:keys [status token] running :hub} @(:agents host)
        {:keys [client client-title]} @chat
        with-tools (fn [connected]
                     (task/then (mcp-client/list-tools! connected)
                                (fn [listed]
                                  (swap! chat assoc :client connected :client-title model)
                                  {:client connected :tools listed})))
        connect! (fn []
                   (-> (if client (mcp-client/close! client) (task/resolved nil))
                       (task/then (fn [_]
                                    (mcp-client/connect! {:url (hub/url running)
                                                          :token token
                                                          :client-info {"name" roster/assistant-client "title" model
                                                                        "version" (or (:version host) "")}})))
                       (task/then with-tools)))]
    (cond
      (not= :serving status) (task/rejected (js/Error. "The agent hub is off, and a model can't give tours without it. Turn on codecloud.agents.enabled."))
      (and client (= model client-title)) (task/recover (with-tools client) (fn [_error] (connect!)))
      :else (connect!))))

(defn- answer! [{:keys [host chat cloud-name] :as context} {:keys [id provider model conversation ^js controller]} api-key
                {:keys [client] listed :tools}]
  (let [definitions (conversation/tool-definitions listed)
        system (conversation/system-prompt (tools/instructions (settings/agents-reporting) nil)
                                           cloud-name
                                           (boolean (some #(= "point_out" (:name %)) definitions)))]
    (runner/answer!
     {:conversation conversation
      :on-change (fn [_] (announce! context))
      :ask! (fn [turns]
              (task/then (runner/stream-reply! provider
                                               (providers/reply-request provider api-key model
                                                                        {:system system :turns turns :tools definitions
                                                                         :max-tokens conversation/reply-token-cap
                                                                         :cache-lifetime (settings/assistant-cache-lifetime)})
                                               (.-signal controller))
                         (fn [reply]
                           (when-let [usage (providers/usage-words (:usage reply))]
                             ((:log! host) (str model ": " usage ".")))
                           reply)))
      :run-tool! (fn [tool-name input]
                   (task/recover (mcp-client/call-tool! client tool-name input)
                                 (fn [error]
                                   (swap! chat assoc :client nil)
                                   (task/rejected error))))
      :stopped? #(or (:stopped? @chat) (not= id (:run @chat)))})))

(declare ask!)

(defn- end-run!
  "Then asks what came meanwhile."
  [{:keys [chat] :as context} run-id]
  (let [{next-question :next :keys [run]} @chat]
    (when (= run-id run)
      (swap! chat assoc :run nil :next nil :controller nil))
    (if (and next-question (= run-id run))
      (ask! context {:text next-question})
      (announce! context))))

(defn- start-run! [{:keys [host chat] :as context} {:keys [provider model]} question]
  (let [{:keys [id controller conversation] :as run} {:id (str (random-uuid))
                                                      :provider provider
                                                      :model model
                                                      :conversation (:conversation @chat)
                                                      :controller (js/AbortController.)}]
    (swap! conversation #(-> % (conversation/for-model [(:id provider) model]) (conversation/asked question)))
    (swap! chat assoc :run id :controller controller :stopped? false)
    (announce! context)
    (-> (task/all [(secret-store/secret (:secrets host) (key-name (:id provider)))
                   (hub-client! context model)])
        (task/then (fn [[api-key hub]] (answer! context run api-key hub)))
        (task/recover (fn [error] (swap! conversation conversation/noted (task/error-text error))))
        (task/then (fn [_] (end-run! context id))))))

(defn ask!
  "One question at a time. What comes while one runs, as from a tour's
  card, is asked after it. `afresh?` begins a new conversation, as for a new
  tour, so that the last one's isn't paid for again."
  [{:keys [host chat] :as context} {:keys [text afresh?]}]
  (let [question (collections/trimmed text)
        choice (chosen host)]
    (cond
      (nil? question) nil
      (:run @chat) (swap! chat update :next #(if % (str % "\n\n" question) question))
      choice (do (when afresh?
                   (swap! chat assoc :conversation (atom conversation/empty-conversation)))
                 (start-run! context choice question))
      :else (choose-model! host))))

(defn stop! [{:keys [chat]}]
  (when-let [^js controller (:controller @chat)]
    (swap! chat assoc :stopped? true :next nil)
    (.abort controller)))

(defn close!
  "Also ends its session with the hub."
  [{:keys [chat] :as context}]
  (stop! context)
  (when-let [client (:client @chat)]
    (swap! chat assoc :client nil)
    (mcp-client/close! client)))
