(ns vscode-basics
  "CodeCloud starting, its commands, and its cloud."
  (:require ["fs" :as fs]
            ["http" :as http]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- starting [editor]
  (p/let [ready (wait/until #(string/includes? (vscode/extension-log editor) "CodeCloud is ready") 30000)]
    (check! "CodeCloud starts in VS Code" ready (vscode/extension-log editor))))

(defn- palette [page]
  (p/let [_ (.press (.-keyboard page) "F1")
          _ (wait/until #(dom/visible? page ".quick-input-widget input") 10000)
          _ (.type (.-keyboard page) "CodeCloud: " #js {:delay 5})
          rows (wait/until #(p/let [found (vscode/quick-pick-rows page)] (when (>= (count found) 5) found)) 10000)
          _ (.press (.-keyboard page) "Escape")]
    (check! "the command palette lists CodeCloud's commands"
            (every? (fn [title] (some #(string/includes? % title) rows))
                    ["Enter Cloud View" "Connect an Agent" "Create Cloud Here" "Follow an Agent"])
            rows)))

(defn- searching [frame]
  (p/let [_ (vscode/focus-cloud! frame)
          _ (.press (.-keyboard (.page frame)) "/")
          opened (wait/until #(dom/visible? frame ".hud-search") 5000)
          _ (.type (.-keyboard (.page frame)) "util" #js {:delay 20})
          options (wait/until #(p/let [found (dom/texts frame ".search-option-name")] (when (some #{"demo.util"} found) found)) 5000)
          _ (.press (.-keyboard (.page frame)) "Escape")]
    (check! "/ opens the search in the webview" opened)
    (check! "the search finds the folder's namespaces" (some? options) options)))

(defn- totals [frame folder]
  (p/let [_ (dom/click! frame ".totals-toggle")
          counted (wait/until #(dom/pages-of frame "Clojure") 5000)
          file-types (p/all [(dom/pages-of frame "Markdown") (dom/pages-of frame "EDN")])
          _ (fixtures/write! folder "src/demo/extra.cljc" "(ns demo.extra)\n")
          grown (wait/until #(p/let [pages (dom/pages-of frame "Clojure")] (when (= "3" pages) pages)) 20000)
          _ (dom/click! frame ".totals-toggle")]
    (check! "the totals count the folder's pages" (= "2" counted) counted)
    (check! "its README and deps.edn count as file types" (= ["1" "1"] (vec file-types)) file-types)
    (check! "a file written on disk joins the cloud" (= "3" grown) grown)))

(defn- settings-as-text [page]
  (p/let [_ (vscode/run-command! page "CodeCloud: Edit Cloud Settings")
          opened (wait/until #(p/let [lines (dom/texts page ".monaco-editor .view-line")]
                                (when (some (fn [line] (string/includes? line ":ignore")) lines) lines))
                             10000)]
    (check! "Edit Cloud Settings opens the cloud file as text" (some? opened))
    (vscode/run-command! page "View: Close Editor")))

(defn- cloud-tab-active? [page]
  (dom/present? page ".editor-group-container.active .tab.active[aria-label*='codecloud.cld']"))

(defn- zooming [page]
  (p/let [_ (vscode/open-file! page "src/demo/util.cljc")
          _ (vscode/run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          _ (wait/pause 1000)
          after-one (cloud-tab-active? page)
          _ (vscode/run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          _ (vscode/run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          _ (vscode/run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          opened (wait/until #(cloud-tab-active? page) 15000)]
    (check! "a press of the zoom-out key shrinks the code first" (and opened (not after-one))
            {:file-in-front opened :cloud-in-front after-one})
    (check! "the fourth press opens the file's cloud" opened)))

(defn- stand-in-model!
  "Serves the OpenAI chat API on `port` with one model, stand-in, which
  streams `answer` to any question, resolving to the server."
  [port answer]
  (js/Promise.
   (fn [fulfill _reject]
     (let [stream-event (fn [delta finish] (str "data: " (js/JSON.stringify (clj->js {:choices [{:delta delta :finish_reason finish}]})) "\n\n"))
           ^js server (.createServer http
                                     (fn [^js request ^js response]
                                       (if (string/ends-with? (.-url request) "/models")
                                         (do (.setHeader response "Content-Type" "application/json")
                                             (.end response (js/JSON.stringify (clj->js {:data [{:id "stand-in"}]}))))
                                         (do (.setHeader response "Content-Type" "text/event-stream")
                                             (.write response (stream-event {:content answer} nil))
                                             (.write response (stream-event {} "stop"))
                                             (.end response "data: [DONE]\n\n")))))]
       (.listen server port "127.0.0.1" #(fulfill server))))))

(defn- choose-stand-in!
  "Adds the stand-in at `port` as another OpenAI-compatible server and
  chooses its model, as a person would through the pickers."
  [page port]
  (p/let [_ (vscode/run-command! page "CodeCloud: Choose the Assistant's Model" "Another OpenAI-compatible server")
          _ (vscode/answer-input! page "Another OpenAI-compatible server" (str "http://127.0.0.1:" port "/v1"))
          _ (vscode/answer-input! page "API key" "")
          picked (vscode/pick-choice! page "stand-in")]
    ;; The models' picker closes at once when the cloud's webview takes the
    ;; focus back from the key's box; the command offers them again.
    (or picked (vscode/run-command! page "CodeCloud: Choose the Assistant's Model" "stand-in"))))

(defn- assistant-pane!
  "Opens the cloud's assistant pane, unless it already shows."
  [page frame]
  (p/let [shown (dom/visible? frame ".hud-assistant .assistant-input")]
    (when-not shown
      (p/do (vscode/focus-cloud! frame)
            (.press (.-keyboard page) "q")
            (wait/until #(dom/visible? frame ".hud-assistant .assistant-input") 10000)))))

(defn- conversation-shown
  "The questions and answers in the pane of the cloud in `frame` once they
  hold the test's question and the stand-in's answer, or nil."
  [frame]
  (p/let [questions (dom/texts frame ".hud-assistant .assistant-question")
          answers (dom/texts frame ".hud-assistant .assistant-answer")]
    (when (and (some #(string/includes? % "Where does the cloud start?") questions)
               (some #(string/includes? % "folder holding") answers))
      [questions answers])))

(defn- keeping-the-conversation
  "Asks the stand-in model a question in the cloud, closes the cloud's tab,
  and opens the cloud again, whose pane still holds the conversation."
  [page]
  (p/let [port (process/free-port)
          server (stand-in-model! port "At the folder holding its cloud file.")
          _ (check/on-finish! #(.close server))
          chosen (choose-stand-in! page port)
          frame (vscode/enter-cloud! page)
          _ (assistant-pane! page frame)
          _ (.click (.locator frame ".hud-assistant .assistant-input"))
          _ (.type (.-keyboard page) "Where does the cloud start?" #js {:delay 10})
          _ (.press (.-keyboard page) "Enter")
          answered (wait/until #(conversation-shown frame) 15000)
          _ (vscode/run-command! page "View: Close Editor")
          closed (wait/until #(p/let [open (cloud-tab-active? page)] (not open)) 10000)
          reopened (vscode/enter-cloud! page)
          _ (assistant-pane! page reopened)
          kept (wait/until #(conversation-shown reopened) 10000)]
    (check! "the assistant answers through a model chosen in the pickers" (and chosen answered)
            {:chosen chosen :answered answered})
    (check! "the conversation outlasts its cloud's tab" (and closed kept) {:closed closed :kept kept})))

(defn- explorer-click!
  "Opens a file at the top of the folder from the explorer with one click,
  as VS Code opens a preview."
  [page file-name]
  (p/let [_ (vscode/run-command! page "View: Show Explorer")
          row (wait/until #(p/let [present (dom/present? page (str ".explorer-folders-view .monaco-list-row[aria-label*='" file-name "']"))]
                             (when present (.first (.locator page (str ".explorer-folders-view .monaco-list-row[aria-label*='" file-name "']")))))
                          10000)]
    (.click row)))

(defn- keeping-the-tab
  "Opens the cloud from the explorer, as a preview, then another file the
  same way, which would take a preview's place."
  [page]
  (p/let [_ (vscode/run-command! page "View: Close All Editors")
          _ (explorer-click! page "codecloud.cld")
          frame (vscode/cloud-frame page 30000)
          _ (wait/until #(dom/visible? frame ".hud-title") 30000)
          _ (explorer-click! page "deps.edn")
          opened (wait/until #(dom/present? page ".tab.active[aria-label*='deps.edn']") 10000)
          kept (dom/present? page ".tab[aria-label*='codecloud.cld']")]
    (check! "a cloud opened from the explorer keeps its tab when another file opens after it" (and opened kept)
            {:other-file-opened opened :cloud-tab-kept kept})))

(defn- creating [folder]
  (p/let [editor (vscode/launch! folder {"files.simpleDialog.enable" true})
          page (:page editor)
          _ (wait/until #(string/includes? (vscode/extension-log editor) "CodeCloud is ready") 30000)
          _ (vscode/run-command! page "CodeCloud: Create Cloud Here")
          _ (vscode/quick-input-asking! page "Create Cloud Here")
          _ (wait/pause 500)
          _ (.press (.-keyboard page) "Enter")
          made (wait/until #(fs/existsSync (path/join folder "codecloud.cld")) 15000)
          frame (vscode/cloud-frame page 30000)]
    (check! "Create Cloud Here writes a cloud file in the folder chosen" made)
    (check! "and opens the new cloud" (some? frame))))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
          bare-folder (let [target (fixtures/copy! "test/e2e/fixtures/demo" "bare")]
                        (fs/rmSync (path/join target "codecloud.cld"))
                        (fixtures/commit! target "without a cloud file")
                        target)
          editor (vscode/launch! folder)
          page (:page editor)]
     (p/do (starting editor)
           (palette page)
           (p/let [frame (vscode/enter-cloud! page)
                   title (wait/until #(p/let [text (dom/text frame ".hud-title")] (when (string/includes? (str text) "demo") text)) 15000)]
             (check! "Enter Cloud View opens the folder's cloud" (some? title) title)
             (p/do (searching frame)
                   (totals frame folder)))
           (settings-as-text page)
           (zooming page)
           (keeping-the-conversation page)
           (keeping-the-tab page)
           (creating bare-folder)))))
