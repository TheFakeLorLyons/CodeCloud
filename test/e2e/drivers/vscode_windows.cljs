(ns vscode-windows
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.static-server :as static-server]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private window-files ["page.html" "page.css" "page.js" "harvest.pdf"])

(defn- copy-window-files!
  "Copies the window fixtures into `directory`, the page also as index.html."
  [directory]
  (let [source (path/join (job/root) "test-resources" "windows")]
    (fs/mkdirSync directory #js {:recursive true})
    (doseq [file-name window-files]
      (fs/copyFileSync (path/join source file-name) (path/join directory file-name)))
    (fs/copyFileSync (path/join source "page.html") (path/join directory "index.html"))))

(defn- script-ran [frame]
  (wait/until #(p/let [text (dom/evaluate frame "() => document.body ? document.body.innerText : ''")]
                 (when (string/includes? text "The script ran") text))
              15000))

(defn- markdown-window [page]
  (p/let [_ (vscode/open-file! page "README.md")
          _ (vscode/run-command! page "CodeCloud: Open in the Cloud")
          preview (vscode/frame-at page "README.md?preview=")
          heading (when preview
                    (wait/until #(p/let [found (dom/texts preview "h1")]
                                   (some (fn [text] (when (string/includes? text "Demo notes") text)) found))
                                15000))
          bold (when preview (dom/count-of preview "strong"))
          title (when preview (dom/evaluate preview "() => document.title"))]
    (check! "Open in the Cloud shows a Markdown file in a window" (some? heading) heading)
    (check! "VS Code renders the Markdown for the window" (and heading (pos? bold)) bold)
    (check! "and no script the file holds runs" (not= "unsafe" title) title)))

(defn- html-window [page]
  (p/let [_ (vscode/open-file! page "docs/page.html")
          _ (vscode/run-command! page "CodeCloud: Open in the Cloud")
          framed (vscode/frame-at page "page.html")
          ran (when framed (script-ran framed))]
    (check! "Open in the Cloud shows an HTML file in a window" (some? framed))
    (check! "the window serves the page beside its styles and script" (some? ran) ran)))

(defn- pdf-window [page frame folder]
  (p/let [_ (dom/click! frame ".windows-button")
          _ (dom/click-text! frame ".windows-menu .windows-menu-item" "Show a file from this folder")
          _ (vscode/quick-input-asking! page "Show in the Cloud")
          _ (.press (.-keyboard page) "Control+a")
          _ (.type (.-keyboard page) (path/join folder "docs" "harvest.pdf") #js {:delay 5})
          _ (wait/pause 500)
          _ (.press (.-keyboard page) "Enter")
          drawn (wait/until #(p/let [found (dom/evaluate frame "() => [...document.querySelectorAll('.cloud-window canvas')].filter(canvas => canvas.width > 0 && canvas.height > 0).length")]
                               (pos? found))
                            20000)]
    (check! "a PDF picked from the windows menu draws in a window through pdf.js" drawn)))

(defn- web-page [page frame site]
  (p/let [port (process/free-port)
          _ (vscode/run-command! page "CodeCloud: Show a Web Page in the Cloud")
          _ (vscode/quick-input-asking! page "A port on this computer")
          _ (.type (.-keyboard page) (str port) #js {:delay 10})
          _ (.press (.-keyboard page) "Enter")
          waiting (wait/until #(p/let [found (dom/texts frame ".cloud-window .window-message")]
                                 (some (fn [text] (when (string/includes? text (str port)) text)) found))
                              15000)
          {:keys [server]} (static-server/start! site port)
          _ (check/on-finish! #(.close server))
          framed (vscode/frame-at page (str ":" port))
          ran (when framed (script-ran framed))]
    (check! "a port alone opens a window that waits for its server" (some? waiting) waiting)
    (check! "the window shows the page once the server answers" (some? ran) ran)))

(check/run!
 (fn []
   (p/let [folder (let [target (fixtures/copy! "test/e2e/fixtures/demo")]
                    (copy-window-files! (path/join target "docs"))
                    (fixtures/commit! target "window files")
                    target)
           site (path/join (job/work-directory) "site")
           _ (copy-window-files! site)
           editor (vscode/launch! folder {"files.simpleDialog.enable" true})
           page (:page editor)
           _ (vscode/enter-cloud! page)]
     (p/do (markdown-window page)
           (html-window page)
           (p/let [cloud (vscode/enter-cloud! page)]
             (p/do (pdf-window page cloud folder)
                   (web-page page cloud site)))))))
