(ns codecloud.vscode.session.window-messages
  "What each window shows, kept current. Web pages load from their address;
  HTML, Markdown, and notebooks from a local file server so relative links
  work; PDFs and images through the webview."
  (:require [clojure.string :as string]
            [codecloud.io.file-server :as file-server]
            [codecloud.io.files :as files]
            [codecloud.io.ports :as ports]
            [codecloud.io.task :as task]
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
  "The folder a cloud's windows may show files from, the workspace folder
  holding the cloud, or else the cloud's own folder."
  [{:keys [root-directory]}]
  (or (folders/workspace-folder-path-of root-directory) root-directory))

(defn- inside? [folder file-path]
  (let [relative (path/relative folder file-path)]
    (not (or (string/starts-with? relative "..") (path/isAbsolute relative)))))

(defn- source-path
  "A file's path as a window's source, relative to the cloud's folder with
  forward slashes."
  [{:keys [root-directory]} file-path]
  (string/replace (path/relative root-directory file-path) "\\" "/"))

(defn- post-window!
  "Sends what window `window-id` shows, numbering each sending so the view
  shows each change once."
  [{:keys [state] :as session} window-id fields]
  (let [version (get-in (swap! state update-in [:windows window-id :version] (fnil inc 0)) [:windows window-id :version])]
    (common/post! session (protocol/message :host/window (assoc fields :id window-id :version version)))))

(defn- follow!
  "Keeps window `window-id` following `watcher`, letting go of what it
  followed before."
  [{:keys [state]} window-id watcher]
  (some-> (get-in @state [:windows window-id :watcher]) vector api/dispose!)
  (swap! state assoc-in [:windows window-id :watcher] watcher))

(defn- file-server
  "Resolves to the session's file server for its content folder, started
  the first time an HTML window asks."
  [{:keys [state] :as session}]
  (or (:file-server @state)
      (let [started (file-server/start! (content-folder session))]
        (swap! state assoc :file-server started)
        started)))

(defn- served-address
  "Where the file server `url` serves `file-path` from."
  [session url file-path]
  (str url (string/join "/" (map js/encodeURIComponent
                                 (string/split (path/relative (content-folder session) file-path) #"[/\\]")))))

(defn- send-address!
  "Sends `address` as a window's page, as it reaches VS Code's window,
  with any further `fields`."
  [session window-id address fields]
  (-> (panels/external-uri address)
      (task/then (fn [external] (post-window! session window-id (assoc fields :url external))))
      (task/recover (fn [error] (post-window! session window-id {:error (task/error-text error)})))))

(defn- publish!
  "Serves `body-html` as window `window-id`'s page at `file-path`'s own
  address, and sends the window that address with the body and look, so a
  page already open takes them in place."
  [{:keys [host] :as session} window-id file-path body-html]
  (task/then (file-server session)
             (fn [{:keys [url] served-pages :documents}]
               (let [look (previews/theme-class (theme/theme-kind))]
                 (swap! served-pages assoc (str window-id)
                        (previews/page body-html {:extension-uri (:extension-uri host) :body-class look}))
                 (send-address! session window-id (str (served-address session url file-path) "?preview=" (js/encodeURIComponent window-id))
                                {:html body-html :body-class look})))))

(defn- send-markdown!
  "Sends the Markdown's text, unsaved changes included, as VS Code renders
  it, or the text alone with the address its images are relative to when
  VS Code cannot render it."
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

(defn- send-notebook!
  "Sends the notebook as VS Code reads it, unsaved changes and outputs
  included."
  [session window-id file-path]
  (-> (previews/notebook-html file-path)
      (task/then #(publish! session window-id file-path %))
      (task/recover (fn [error] (post-window! session window-id {:error (task/error-text error)})))))

(defn- withdraw!
  "Stops serving window `window-id`'s page."
  [{:keys [state]} window-id]
  (some-> (:file-server @state) (task/then (fn [{served-pages :documents}] (swap! served-pages dissoc (str window-id))))))

(defn- wait-for-server!
  "Calls `ready!` once the server `address` names on this computer answers,
  at once for other hosts. Meanwhile the window says what it waits for, and
  after five minutes that nothing answered."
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

(defn- send-file-window!
  "Sends a file window what it shows."
  [{:keys [panel] :as session} {:keys [id kind]} file-path]
  (case kind
    :markdown (send-markdown! session id file-path)
    :notebook (send-notebook! session id file-path)
    :html (task/then (file-server session)
                     (fn [{:keys [url]}] (send-address! session id (served-address session url file-path) {})))
    (post-window! session id {:url (panels/webview-uri panel (api/file-uri file-path))})))

(defn- load-file-window!
  "Sends a file window its content and follows the file, or its folder
  for an HTML page, whose scripts and styles change too."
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
  "Sends each window of a kind in `kinds` showing a file `changed?` holds
  its content again, settling quick changes into one."
  [{:keys [state root-directory] :as session} kinds changed?]
  (let [settle-milliseconds 150]
    (doseq [[window-id {{:keys [kind source] :as window} :window}] (:windows @state)
            :let [file-path (path/resolve root-directory source)]
            :when (and (contains? kinds kind) (changed? file-path))]
      (common/debounce! session [:window window-id] settle-milliseconds #(send-file-window! session window file-path)))))

(defn follow-editors!
  "Sends Markdown and notebook windows their files as VS Code's editors
  change them, before they are saved. Returns disposables."
  [session]
  [(documents/on-document-change! (fn [document text-changed?]
                                    (when text-changed?
                                      (resend-windows! session #{:markdown} #{(documents/document-path document)}))))
   (documents/on-notebook-change! (fn [file-path] (resend-windows! session #{:notebook} #{file-path})))])

(defn resend-previews!
  "Sends Markdown and notebook windows their pages again, as after the
  theme changes."
  [session]
  (resend-windows! session #{:markdown :notebook} any?))

(defn open-window!
  "Opens a window in the session's view and brings the cloud forward."
  [{:keys [panel] :as session} window]
  (common/post! session (protocol/message :host/open-window window))
  (panels/reveal-panel! panel))

(defn file-window
  "The window that shows `file-path` in the session's view, or nil when no
  window shows files of its kind or the file lies outside its folder."
  [session file-path]
  (when-let [kind (windows-state/file-kind file-path)]
    (when (inside? (content-folder session) file-path)
      {:kind kind :source (source-path session file-path)})))

(defn stop!
  "Lets go of every window's watcher and the file server."
  [{:keys [state]}]
  (doseq [[_window-id {:keys [watcher]}] (:windows @state)
          :when watcher]
    (api/dispose! [watcher]))
  (some-> (:file-server @state) (task/then (fn [{:keys [close!]}] (close!)))))
