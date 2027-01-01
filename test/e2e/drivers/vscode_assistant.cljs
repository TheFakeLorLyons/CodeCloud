(ns vscode-assistant
  "A model of one's own gives a tour. A server in this job stands in for
  it: asked for a tour it writes one, and what is typed on a card it answers
  there. As DeepSeek does, it reasons, and refuses a request in which a reply
  of its own lacks that."
  (:require ["http" :as http]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private questions
  "What the model was asked, in order."
  (atom []))

(def ^:private typing?
  "The model is at work meanwhile, however slow the machine types."
  (atom false))

(defn- tool-call [tool-name arguments]
  {:message {:role "assistant" :content nil
             :tool_calls [{:id (str "call-" (count @questions)) :type "function"
                           :function {:name tool-name :arguments (js/JSON.stringify (clj->js arguments))}}]}
   :finish_reason "tool_calls"})

(defn- reply-to [{:keys [role content]}]
  (let [typed (second (re-find #"I typed: ([\s\S]*)" (str content)))]
    (cond
      (or (= "tool" role) (string/includes? (str content) "I picked")) {:message {:role "assistant" :content "Done."} :finish_reason "stop"}
      typed (tool-call "tour_answer" {:text (str "You typed: " (string/replace typed #"\s+" " "))})
      :else (tool-call "tour_cards" {:title "Totals" :cards [{:title "The sum" :say "It adds." :code [{:file "src/demo/util.cljc" :show ["total"]}]}
                                                             {:title "The end" :say "Thanks." :options ["Later"]}]}))))

(def ^:private refused
  "Whether a request was."
  (atom false))

(def ^:private earlier-replies
  "How many the latest request to each model had, by the model's name."
  (atom {}))

(defn- refuses? [replies]
  (not-every? #(string? (:reasoning_content %)) replies))

(defn- answer-request! [^js request ^js response]
  (let [chunks #js []
        thinking-milliseconds 1200
        send! (fn [data & [status]]
                (.writeHead response (or status 200) #js {"content-type" "application/json"})
                (.end response (js/JSON.stringify (clj->js data))))]
    (.on request "data" #(.push chunks %))
    (.on request "end"
         (fn []
           (if (= "GET" (.-method request))
             (send! {:data [{:id "stand-in"} {:id "understudy"}]})
             (let [{:keys [messages model]} (js->clj (js/JSON.parse (.toString (js/Buffer.concat chunks) "utf8")) :keywordize-keys true)
                   replies (filter #(= "assistant" (:role %)) messages)
                   latest (last messages)]
               (swap! earlier-replies assoc model (count replies))
               (when (= "user" (:role latest)) (swap! questions conj (:content latest)))
               (p/do (p/delay thinking-milliseconds)
                     (wait/until #(not @typing?) 20000)
                     (if (refuses? replies)
                       (do (reset! refused true)
                           (send! {:error {:message "The `reasoning_content` in the thinking mode must be passed back to the API."}} 400))
                       (send! {:choices [(assoc-in (reply-to latest) [:message :reasoning_content] "Hm.")]})))))))))

(defn- serve!
  "Resolves to the server's address."
  []
  (let [^js server (http/createServer answer-request!)]
    (check/on-finish! #(.close server))
    (js/Promise. (fn [resolve]
                   (.listen server 0 "127.0.0.1" #(resolve (str "http://127.0.0.1:" (.-port (.address server)) "/v1")))))))

(defn- chosen [page address]
  (p/let [_ (vscode/run-command! page "CodeCloud: Choose a Model for Tours")
          keeps-in-list (vscode/quick-input-keeps-keyboard? page "Add a provider")
          _ (vscode/pick-choice! page "Another OpenAI-compatible server")
          keeps-in-box (vscode/quick-input-keeps-keyboard? page "Another OpenAI-compatible server")
          address-taken (vscode/answer-input! page "The server's address" address)
          key-taken (vscode/answer-input! page "secret storage" "")
          keeps-in-models (vscode/quick-input-keeps-keyboard? page "Choose a model for tours")
          picked (vscode/pick-choice! page "stand-in")]
    (check! "each box that opens after another has the keyboard, and not the cloud"
            (and keeps-in-list keeps-in-box keeps-in-models) [keeps-in-list keeps-in-box keeps-in-models])
    (check! "a server of one's own has models to choose from" (and address-taken key-taken picked) [address-taken key-taken picked])))

(defn- asked [frame]
  (p/let [_ (wait/until #(dom/visible? frame ".tours-button") 10000)
          _ (dom/click! frame ".tours-button")
          _ (dom/text-becomes! frame ".agent-choice.is-selected" "stand-in")
          _ (.fill (.locator frame ".hud-tours .compose-input") "how totals work")
          _ (dom/click! frame ".ask-agent")
          at-work (dom/text-becomes! frame ".model-at-work" "The agent (stand-in) is at work")
          notice (dom/text-becomes! frame ".tour-invitation" "Totals, 2 slides")
          _ (dom/click-text! frame ".tour-invitation button" "Start")
          _ (dom/click! frame ".overview-begin")
          waits (dom/text-becomes! frame ".talk-standing" "waits for you")]
    (check! "asked for a tour, the pane tells that it is at work, and it writes one" (and at-work notice) [at-work notice @questions])
    (check! "it is on the tour it wrote" (string/includes? (str waits) "stand-in") waits)))

(defn- talked [page frame]
  (p/let [say! (fn [text]
                 (p/do (dom/click! frame ".hud-board .compose-input")
                       (.type (.-keyboard page) text #js {:delay 5})
                       (.press (.-keyboard page) "Enter")))
          _ (reset! typing? true)
          _ (say! "First?")
          at-work (dom/text-becomes! frame ".talk-standing" "is at work")
          _ (say! "Second?")
          _ (say! "Third?")
          _ (reset! typing? false)
          first-answer (dom/text-becomes! frame ".card-talk .said-by-agent" "You typed: First?")
          later-answer (dom/text-becomes! frame ".card-talk .said-by-agent" "Third?")
          asked-in-all (count @questions)]
    (check! "what is typed on a card is its next question, and it answers there" (and at-work first-answer) [at-work first-answer])
    (check! "what is typed while it answers is asked after that, at once"
            (and later-answer (string/includes? later-answer "Second?") (= 3 asked-in-all)) [later-answer @questions])))

(defn- picked [page frame]
  (p/let [_ (dom/press! page "Escape")
          _ (dom/press! page "ArrowRight")
          _ (dom/text-becomes! frame ".board-card .card-title" "The end")
          _ (dom/click-text! frame ".card-choices .choice" "Later")
          told (wait/until #(p/resolved (some (fn [question] (when (string/includes? (str question) "I picked “Later”") question)) @questions)) 10000)]
    (check! "it hears of a click too" (some? told) @questions)))

(defn- changed [page frame]
  (p/let [_ (vscode/run-command! page "CodeCloud: Choose a Model for Tours" "understudy")
          _ (dom/click! frame ".hud-board .compose-input")
          _ (.type (.-keyboard page) "Fourth?" #js {:delay 5})
          _ (.press (.-keyboard page) "Enter")
          answer (dom/text-becomes! frame ".card-talk .said-by-agent" "You typed: Fourth?")
          replies @earlier-replies]
    (check! "no request lacks the reasoning that DeepSeek wants back" (and (not @refused) (< 3 (get replies "stand-in" 0))) replies)
    (check! "a model chosen on the tour goes on with it, in a conversation of its own" (and answer (> 3 (get replies "understudy" 9)))
            [answer replies])))

(check/run!
 (fn []
   (p/let [address (serve!)
           folder (fixtures/copy! "test/e2e/fixtures/demo")
           {:keys [page]} (vscode/launch! folder)
           frame (vscode/enter-cloud! page)]
     (p/do (chosen page address)
           (asked frame)
           (talked page frame)
           (picked page frame)
           (changed page frame)))))
