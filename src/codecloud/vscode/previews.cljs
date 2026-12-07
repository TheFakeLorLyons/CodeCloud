(ns codecloud.vscode.previews
  "Markdown and notebook pages rendered by VS Code, with the scripts and
  styles extensions contribute to Markdown previews. A strict content policy
  runs only those scripts, never one the file holds."
  (:require [clojure.string :as string]
            [codecloud.io.task :as task]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.capabilities :as capabilities]
            [codecloud.vscode.webview :as webview]
            ["fs" :as fs]
            ["path" :as path]))

(defn- escaped [text]
  (-> (str text)
      (string/replace "&" "&amp;")
      (string/replace "<" "&lt;")
      (string/replace ">" "&gt;")
      (string/replace "\"" "&quot;")))

(defonce ^:private read-texts (atom {}))

(defn- file-text
  "The text of a file extensions or CodeCloud ship, read once a session."
  [file-path]
  (or (get @read-texts file-path)
      (let [text (try (fs/readFileSync file-path "utf8") (catch :default _error ""))]
        (swap! read-texts assoc file-path text)
        text)))

(defn- contributed
  "The text of each file extensions contribute under `point`, such as
  markdown.previewScripts."
  [point]
  (map file-text (vscode-extensions/contributed-paths point)))

(def ^:private update-script
  "Takes new content from the window holding the page and tells
  extensions' scripts, as VS Code's preview does."
  "window.addEventListener('message', event => {
     const update = event.data;
     if (event.source !== window.parent || !update || update.type !== 'codecloud-preview') return;
     document.body.className = update.bodyClass;
     document.getElementById('codecloud-preview').innerHTML = update.html;
     window.dispatchEvent(new CustomEvent('vscode.markdown.updateContent'));
   });")

(defn theme-class
  [theme-kind]
  (if (= :light theme-kind) "is-light" "is-dark"))

(defn page
  "The page showing `body-html`, VS Code's rendering, with CodeCloud's
  base styles from `extension-uri`, the look `body-class` names, and
  extensions' Markdown preview scripts and styles."
  [body-html {:keys [extension-uri body-class]}]
  (let [nonce (webview/fresh-nonce)
        policy (str "default-src 'none'; script-src 'nonce-" nonce "'; style-src 'unsafe-inline';"
                    " img-src http: https: data: blob:; font-src http: https: data:; media-src http: https: data:;"
                    " form-action 'none'; base-uri 'none';")]
    (str "<!DOCTYPE html><html><head><meta charset=\"utf-8\">"
         "<meta http-equiv=\"Content-Security-Policy\" content=\"" policy "\">"
         "<style>" (file-text (path/join (api/uri-path extension-uri) "media" "preview.css")) "</style>"
         (string/join (map #(str "<style>" % "</style>") (contributed "markdown.previewStyles")))
         "</head><body class=\"" body-class "\">"
         "<div id=\"codecloud-preview\">" body-html "</div>"
         (string/join (map #(str "<script nonce=\"" nonce "\">" % "</script>")
                           (cons update-script (contributed "markdown.previewScripts"))))
         "</body></html>")))

;; Notebooks

(def ^:private output-preference
  "Output kinds from richest to plainest; an output shows the first it holds."
  ["text/html" "image/svg+xml" "image/png" "image/jpeg" "image/gif" "text/markdown"
   "application/vnd.code.notebook.error" "application/vnd.code.notebook.stderr"
   "application/vnd.code.notebook.stdout" "text/plain" "application/json"])

(defn- output-html
  "Resolves to a cell's output, a map from each kind it holds to its
  bytes, as HTML in the richest kind it holds."
  [output]
  (let [kind (some #(when (contains? output %) %) output-preference)
        data (get output kind)
        text #(.decode (js/TextDecoder.) data)
        preformatted #(str "<pre>" (escaped (text)) "</pre>")]
    (case kind
      nil (task/resolved "")
      "text/html" (task/resolved (text))
      ("image/svg+xml" "image/png" "image/jpeg" "image/gif")
      (task/resolved (str "<img src=\"data:" kind ";base64," (.toString (js/Buffer.from data) "base64") "\">"))
      "text/markdown" (task/then (capabilities/markdown-html (text)) #(or % (preformatted)))
      "application/vnd.code.notebook.error"
      (let [error (js/JSON.parse (text))]
        (task/resolved (str "<pre class=\"is-error\">" (escaped (str (.-name error) ": " (.-message error))) "</pre>")))
      (task/resolved (preformatted)))))

(defn- cell-html [{:keys [markup? language source outputs]}]
  (if markup?
    (task/then (capabilities/markdown-html source)
               #(str "<section class=\"notebook-cell is-markdown\">" (or % (str "<pre>" (escaped source) "</pre>")) "</section>"))
    (task/then (task/all (map output-html outputs))
               (fn [shown-outputs]
                 (str "<section class=\"notebook-cell is-code\">"
                      "<pre><code class=\"language-" (escaped language) "\">" (escaped source) "</code></pre>"
                      (string/join (map #(str "<div class=\"notebook-output\">" % "</div>") shown-outputs))
                      "</section>")))))

(defn notebook-html
  "Resolves to the notebook at `file-path` as HTML: Markdown cells as the
  preview renders them, code cells as code, and each output in its richest
  kind. Output renderers from extensions stay inside VS Code."
  [file-path]
  (-> (documents/notebook-cells file-path)
      (task/then #(task/all (map cell-html %)))
      (task/then string/join)))
