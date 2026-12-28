(ns codecloud.vscode.session.window-messages
  "What each window shows, kept current. HTML, Markdown, and notebooks come
  from a local file server, so relative links work. PDFs and images come
  through the webview."
  (:require [clojure.string :as string]
            [codecloud.io.file-server :as file-server]
            [codecloud.io.files :as files]
            [codecloud.io.ports :as ports]
            [codecloud.io.task :as task]
            [codecloud.model.source :as source]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.api.theme :as theme]
            [codecloud.vscode.capabilities :as capabilities]
            [codecloud.vscode.previews :as previews]
            [codecloud.vscode.session.common :as common]
            ["path" :as path]))

(defn content-folder
  "Windows only show files from here: the workspace folder, or else the cloud's."
  [{:keys [root-directory]}]
  (or (folders/workspace-folder-path-of root-directory) root-directory))

(defn- inside? [folder file-path]
  (some? (files/path-within folder file-path)))

(defn- source-path [{:keys [root-directory]} file-path]
  (source/forward-slashes (path/relative root-directory file-path)))

(defn- post-window!
  "Numbered, so the view shows each change once."
  [{:keys [state] :as session} window-id fields]
  (let [version (get-in (swap! state update-in [:windows window-id :version] (fnil inc 0)) [:windows window-id :version])]
    (common/post! session (protocol/message :host/window (assoc fields :id window-id :version version)))))

(defn- follow!
  "Lets go of what the window followed before."
  [{:keys [state]} window-id watcher]
  (some-> (get-in @state [:windows window-id :watcher]) vector api/dispose!)
  (swap! state assoc-in [:windows window-id :watcher] watcher))

(defn- file-server
  "Started when first needed."
  [{:keys [state] :as session}]
  (or (:file-server @state)
      (let [started (file-server/start! (content-folder session))]
        (swap! state assoc :file-server started)
        started)))

(defn- served-address [session url file-path]
  (str url (string/join "/" (map js/encodeURIComponent
                                 (string/split (path/relative (content-folder session) file-path) #"[/\\]")))))

(defn- send-address! [session window-id address fields]
  (-> (panels/external-uri address)
      (task/then (fn [external] (post-window! session window-id (assoc fields :url external))))
      (task/recover (fn [error] (post-window! session window-id {:error (task/error-text error)})))))

(defn- publish!
  "Serves `body-html` at the file's own address. A page already open takes
  the new body in place."
  [{:keys [host] :as session} window-id file-path body-html]
  (task/then (file-server session)
             (fn [{:keys [url] served-pages :documents}]
               (let [look (previews/theme-class (theme/theme-kind))]
                 (swap! served-pages assoc (str window-id)
                        (previews/page body-html {:extension-uri (:extension-uri host) :body-class look}))
                 (send-address! session window-id (str (served-address session url file-path) "?preview=" (js/encodeURIComponent window-id))
                                {:html body-html :body-class look})))))

(defn- send-markdown!
  "Sends the bare text when VS Code can't render it."
  [{:keys [panel] :as session} window-id file-path]
  (-> ((common/text-reader session) (source-path session file-path))
      (task/then (fn [text]
                   (if (some? text)
                     (task/then (capabilities/markdown-html text)
                                (fn [html]
                                  (if html
                                    (publish! session window-id file-path html)
                                    (post-window! session window-id
                                                  {:text text
                                                   :base-url (panels/webview-uri panel (api/file-uri (path/dirname file-path)))}))))
                     (post-window! session window-id {:error (str "No file at " (source-path session file-path))}))))
      (task/recover (fn [error] (post-window! session window-id {:error (task/error-text error)})))))

(defn- send-notebook! [session window-id file-path]
  (-> (previews/notebook-html file-path)
      (task/then #(publish! session window-id file-path %))
      (task/recover (fn [error] (post-window! session window-id {:error (task/error-text error)})))))

(defn- withdraw! [{:keys [state]} window-id]
  (some-> (:file-server @state) (task/then (fn [{served-pages :documents}] (swap! served-pages dissoc (str window-id))))))

(defn- wait-for-server!
  "Calls `ready!` once a server on this computer answers, and gives up
  after five minutes. Other hosts don't wait."
  [{:keys [state] :as session} window-id address ready!]
  (if-let [[host port] (ports/local-port address)]
    (let [load-number (get-in (swap! state update-in [:windows window-id :loads] (fnil inc 0)) [:windows window-id :loads])
          current? #(= load-number (get-in @state [:windows window-id :loads]))
          place (str host ":" port)
          retry-milliseconds 1000
          attempts 300]
      (letfn [(attempt [remaining]
                (task/then (ports/answers? host port)
                           (fn [answered?]
                             (when (current?)
                               (cond
                                 answered? (ready!)
                                 (zero? remaining) (post-window! session window-id
                                                                 {:error (str "Nothing answered at " place
                                                                              " for five minutes. Reload the window to try again.")})
                                 :else (do (when (= attempts remaining)
                                             (post-window! session window-id {:waiting (str "Waiting for " place " to answer")}))
                                           (js/setTimeout #(attempt (dec remaining)) retry-milliseconds)))))))]
        (attempt attempts)))
    (ready!)))

(defn- send-file-window! [{:keys [panel] :as session} {:keys [id kind]} file-path]
  (case kind
    :markdown (send-markdown! session id file-path)
    :notebook (send-notebook! session id file-path)
    :html (task/then (file-server session)
                     (fn [{:keys [url]}] (send-address! session id (served-address session url file-path) {})))
    (post-window! session id {:url (panels/webview-uri panel (api/file-uri file-path))})))

(defn- load-file-window!
  "An HTML page follows its whole folder, for its scripts and styles."
  [session {:keys [id kind source] :as window}]
  (let [file-path (path/resolve (:root-directory session) source)
        settle-milliseconds 150
        resend! #(send-file-window! session window file-path)]
    (cond
      (not (inside? (content-folder session) file-path))
      (post-window! session id {:error (str source " lies outside the workspace folder, which windows show files from.")})

      (not (files/path-exists? file-path)) (post-window! session id {:error (str "No file at " source)})

      :else (let [refresh! (fn [_changed] (common/debounce! session [:window id] settle-milliseconds resend!))]
              (resend!)
              (follow! session id (if (= :html kind)
                                    (folders/watch! (path/dirname file-path) "**/*" refresh!)
                                    (folders/watch! (path/dirname file-path) (path/basename file-path) refresh!)))))))

(defmethod common/handle-message :view/window-open [{:keys [state] :as session} {:keys [id kind source] :as window}]
  (swap! state assoc-in [:windows id :window] window)
  (if (= :web kind)
    (do (follow! session id nil)
        (wait-for-server! session id source #(send-address! session id source {})))
    (load-file-window! session window)))

(defmethod common/handle-message :view/window-close [{:keys [state] :as session} {:keys [id]}]
  (follow! session id nil)
  (withdraw! session id)
  (swap! state update :windows dissoc id))

(defmethod common/handle-message :view/window-pick-file [{:keys [root-directory] :as session} _message]
  (task/then (prompts/pick-file root-directory "Pages, documents, and images" (clj->js windows-state/file-extensions))
             (fn [file-path]
               (cond
                 (nil? file-path) nil
                 (not (inside? (content-folder session) file-path))
                 (common/post-notice! session "Windows show files from the workspace folder that holds the cloud.")
                 :else (common/post! session (protocol/message :host/open-window
                                                               {:kind (windows-state/file-kind file-path)
                                                                :source (source-path session file-path)}))))))

(defmethod common/handle-message :view/window-reveal [{:keys [root-directory]} {:keys [kind source]}]
  (if (= :web kind)
    (panels/open-external! source)
    (panels/open-with-default-editor! (path/resolve root-directory source))))

(defn- resend-windows!
  "`changed?` takes a path. Quick changes settle into one."
  [{:keys [state root-directory] :as session} kinds changed?]
  (let [settle-milliseconds 150]
    (doseq [[window-id {{:keys [kind source] :as window} :window}] (:windows @state)
            :let [file-path (path/resolve root-directory source)]
            :when (and (contains? kinds kind) (changed? file-path))]
      (common/debounce! session [:window window-id] settle-milliseconds #(send-file-window! session window file-path)))))

(defn follow-editors!
  "Shows changes before they are saved."
  [session]
  [(documents/on-document-change! (fn [document text-changed?]
                                    (when text-changed?
                                      (resend-windows! session #{:markdown} #{(documents/document-path document)}))))
   (documents/on-notebook-change! (fn [file-path] (resend-windows! session #{:notebook} #{file-path})))])

(defn resend-previews! [session]
  (resend-windows! session #{:markdown :notebook} any?))

(defn open-window! [{:keys [panel] :as session} window]
  (common/post! session (protocol/message :host/open-window window))
  (panels/reveal-panel! panel))

(defn file-window
  "nil for files no window shows, or outside the folder."
  [session file-path]
  (when-let [kind (windows-state/file-kind file-path)]
    (when (inside? (content-folder session) file-path)
      {:kind kind :source (source-path session file-path)})))

(defn stop! [{:keys [state]}]
  (doseq [[_window-id {:keys [watcher]}] (:windows @state)
          :when watcher]
    (api/dispose! [watcher]))
  (some-> (:file-server @state) (task/then (fn [{:keys [close!]}] (close!)))))
