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

(def ^:private window-files ["page.html" "page.css" "page.js" "harvest.pdf" "long.html"])

(defn- copy-window-files!
  "The page also as index.html."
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

(defn- notice-from-page
  "What the cloud shows when the page in a window sends it a notice as
  CodeCloud's host would, written as codecloud.packed does. nil is right."
  [frame framed]
  (let [forged "From the page in the window"
        message (js/JSON.stringify (clj->js [["type" "host/notice" "message"] [[0 2]] [0 [-1 1] forged]]))
        patience-milliseconds 3000]
    (p/let [_ (dom/evaluate framed "message => window.parent.postMessage(message, '*')" message)]
      (wait/until #(p/let [shown (dom/evaluate frame "() => document.body.innerText")]
                     (when (string/includes? shown forged) forged))
                  patience-milliseconds))))

(defn- web-page [page frame site]
  (p/let [port (process/free-port)
          _ (vscode/run-command! page "CodeCloud: Show a Web Page in the Cloud")
          _ (vscode/answer-input! page "A port on this computer" (str port))
          waiting (wait/until #(p/let [found (dom/texts frame ".cloud-window .window-message")]
                                 (some (fn [text] (when (string/includes? text (str port)) text)) found))
                              15000)
          {:keys [server]} (static-server/start! site port)
          _ (check/on-finish! #(.close server))
          framed (vscode/frame-at page (str ":" port))
          ran (when framed (script-ran framed))
          believed (when ran (notice-from-page frame framed))]
    (check! "a port alone opens a window that waits for its server" (some? waiting) waiting)
    (check! "the window shows the page once the server answers" (some? ran) ran)
    (check! "the cloud takes no message from a page in a window" (and ran (nil? believed)) believed)))

(defn- still-box
  "Once it has held still for a second, so a flight has ended."
  [frame selector]
  (let [sample-milliseconds 500]
    (wait/until #(p/let [first-box (dom/box frame selector)
                         _ (p/delay sample-milliseconds)
                         second-box (dom/box frame selector)
                         _ (p/delay sample-milliseconds)
                         third-box (dom/box frame selector)]
                   (when (and third-box (= first-box second-box third-box)) third-box))
                20000)))

(defn- held-page
  "Drawn at 150%, where Chromium once lost every drag into a shrunk window."
  [folder site]
  (p/let [editor (vscode/launch! folder {} {:scale 1.5})
          page (:page editor)
          cloud (vscode/enter-cloud! page)
          port (process/free-port)
          {:keys [server]} (static-server/start! site port)
          _ (check/on-finish! #(.close server))
          _ (dom/click! cloud ".windows-button")
          address (.locator cloud ".windows-menu .windows-address-form input")
          _ (.fill address (str port "/long.html"))
          _ (.press address "Enter")
          frame (vscode/frame-at page (str port "/long.html"))
          _ (wait/until #(p/let [rows (dom/evaluate frame "() => document.querySelectorAll('p').length")] (pos? rows)) 15000)
          body-selector ".cloud-window:has(iframe[src*='long.html']) .window-body"
          ;; The cloud flies to a new window, so its place counts once it
          ;; holds still, and again once the window holds the pointer.
          [x y] (p/then (still-box cloud body-selector) dom/center)
          _ (.click (.-mouse page) x y)
          held (wait/until #(dom/present? cloud ".cloud-window.is-active:has(iframe[src*='long.html'])") 3000)
          body (still-box cloud body-selector)
          laid-out (dom/laid-out-width frame (:width body))
          {:keys [scrolled selected] :as reached} (dom/scroll-and-select! page frame body)]
    (check! "a click on a web page's window hands it the pointer" (some? held))
    (check! "the held window lays its page out at the size it shows" (< (js/Math.abs (- laid-out (:width body))) 2)
            {:laid-out laid-out :shown (:width body)})
    (check! "the wheel scrolls the page in its window" (some? scrolled) reached)
    (check! "a drag selects the page's text with VS Code drawing at 150%" (seq selected) reached)))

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
                   (web-page page cloud site)))
           (held-page folder site)))))
