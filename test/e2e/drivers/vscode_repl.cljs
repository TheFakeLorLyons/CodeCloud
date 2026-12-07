(ns vscode-repl
  "The REPL against nbb's nREPL server."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- start-nrepl!
  "Starts nbb's nREPL server in `folder`, resolving to its port once it
  writes .nrepl-port."
  [folder]
  (p/let [port (process/free-port)
          child (process/start! js/process.execPath
                                [(path/join (job/root) "node_modules" "nbb" "cli.js")
                                 "--classpath" "src" "nrepl-server" ":port" (str port)]
                                {:cwd folder :log-file (path/join (job/work-directory) "nrepl.log")})
          _ (check/on-finish! #(process/kill-tree! child))
          written (wait/until #(fs/existsSync (path/join folder ".nrepl-port")) 30000)]
    (when-not written (throw (js/Error. "nbb's nREPL server never wrote its port file")))
    port))

(defn- keyboard [frame] (.-keyboard (.page frame)))

(defn- log-text [frame]
  (p/let [found (dom/texts frame ".hud-repl .repl-log")]
    (string/join "\n" found)))

(defn- opening [frame port]
  (p/let [_ (dom/click! frame ".repl-button")
          shown (wait/until #(dom/has-class? frame ".hud-repl" "is-open") 10000)
          connected (wait/until #(p/let [text (log-text frame)] (when (string/includes? text (str "on port " port)) text)) 20000)]
    (check! "the REPL button opens the REPL pane" shown)
    (check! "its first tab connects to the server the port file names" (some? connected) connected)))

(defn- typing [frame]
  (p/let [_ (dom/click! frame ".hud-repl .repl-input")
          _ (.type (keyboard frame) "(+ 40 2)" #js {:delay 20})
          _ (.press (keyboard frame) "Enter")
          answered (wait/until #(p/let [values (dom/texts frame ".hud-repl .repl-line.is-value")] (some #{"42"} values)) 10000)
          _ (.press (keyboard frame) "Escape")]
    (check! "code typed into the pane evaluates in nbb" (some? answered))))

(defn- from-a-page [page]
  (p/let [frame (vscode/edit-in-cloud! page "src/demo/util.cljc")
          ;; The fourth line lies inside total's definition.
          _ (when frame
              (p/do (.press (keyboard frame) "Control+Home")
                    (.press (keyboard frame) "ArrowDown")
                    (.press (keyboard frame) "ArrowDown")
                    (.press (keyboard frame) "ArrowDown")
                    (.press (keyboard frame) "Alt+Enter")))
          tags (when frame
                 (wait/until #(p/let [found (dom/texts frame ".inline-result")]
                                (when (some (fn [tag] (string/includes? tag "demo.util/total")) found) found))
                             15000))
          echoed (when frame
                   (wait/until #(p/let [text (log-text frame)] (when (string/includes? text "(defn total") text)) 5000))]
    (check! "a click on util's code edits it" (some? frame))
    (check! "Alt+Enter on the page shows the top-level form's value there" (some? tags) tags)
    (check! "the REPL pane echoes the form evaluated from the page" (some? echoed))
    (when frame
      (p/do (.press (keyboard frame) "Escape")
            (.press (keyboard frame) "Escape")))))

(defn- from-the-editor [page]
  (p/let [_ (vscode/open-file! page "src/demo/core.cljc")
          ;; floor-area calls area, defined above it, so the file loads first.
          _ (vscode/run-command! page "CodeCloud: Load/Evaluate Current File")
          loaded (wait/until #(p/let [found (vscode/line-end-texts page)]
                                (some (fn [text] (when (string/starts-with? text "=>") text)) found))
                             20000)
          ;; The fifteenth line lies inside floor-area's definition.
          _ (vscode/go-to-line! page 15)
          _ (vscode/run-command! page "CodeCloud: Evaluate the Top-Level Form")
          written (wait/until #(p/let [found (vscode/line-end-texts page)]
                                 (some (fn [text] (when (string/includes? text "demo.core/floor-area") text)) found))
                              20000)
          frame (vscode/enter-cloud! page)
          echoed (wait/until #(p/let [text (log-text frame)] (when (string/includes? text "(defn floor-area") text)) 10000)]
    (check! "Load/Evaluate Current File loads the file in VS Code's editor" (some? loaded) loaded)
    (check! "a form evaluated from VS Code's editor shows its value after its line" (some? written) written)
    (check! "the cloud's REPL pane echoes the form evaluated from the editor" (some? echoed))))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           port (start-nrepl! folder)
           ;; At 100 the first press of the zoom-out key opens the cloud.
           editor (vscode/launch! folder {"codecloud.zoomOutThreshold" 100})
           page (:page editor)
           frame (vscode/enter-cloud! page)]
     (p/do (opening frame port)
           (typing frame)
           (from-a-page page)
           (from-the-editor page)))))
