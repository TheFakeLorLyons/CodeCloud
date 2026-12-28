(ns codecloud.vscode.session.model-messages
  "Models in the cloud, kept current: a glTF file as it is, and a script by
  the program that makes a model of it."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.io.workshop :as workshop]
            [codecloud.model.makers :as makers]
            [codecloud.model.source :as source]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.settings :as settings]
            ["fs" :as fs]
            ["path" :as path]))

(defn models-folder
  "Of what makers built, outside the project."
  [{:keys [storage-directory]}]
  (path/join storage-directory "models"))

;; Finding and running a maker

(defn- in-usual-place
  "The path itself, the last of those its * matches, or nil."
  [usual-place]
  (when usual-place
    (let [[folder ending] (string/split usual-place #"/\*/")]
      (if ending
        (when (files/folder? folder)
          (last (filter files/path-exists? (map #(path/join folder % ending) (sort (.readdirSync fs folder))))))
        (when (files/path-exists? usual-place) usual-place)))))

(defn- program-path [{:keys [program setting usual-places]}]
  (or (when setting (settings/program-path setting))
      (in-usual-place (get usual-places js/process.platform))
      program))

(defn- allowed!
  "Resolves to whether the viewer lets the program run, asked once for each
  command in a workspace."
  [{:keys [host]} {:keys [maker-name program arguments setting]} source]
  (let [memory-key "codecloud.models.allowed"
        {:keys [workspace-state]} host
        run-label "Run It"
        command-key [program arguments source]
        allowed (or (configuration/remembered workspace-state memory-key) #{})]
    (if (contains? allowed command-key)
      (task/resolved true)
      (task/then (prompts/info-message
                  (if setting
                    (str "This cloud shows a model that " maker-name " builds by running " source ". Run it now, and again whenever its code is saved?")
                    (str "This cloud shows a model built from " source " by running " (pr-str (string/join " " (cons program arguments)))
                         ". Run it now, and again whenever its code is saved?"))
                  run-label "Not Now")
                 (fn [answer]
                   (when (= run-label answer)
                     (configuration/remember! workspace-state memory-key (conj allowed command-key))
                     true))))))

(defn- show-answer!
  "What went wrong also stands on its line, as a problem."
  [{:keys [panel root-directory] :as session} {:keys [id]} {:keys [maker-name setting]} model-path problems
   {:keys [problem line missing?] problem-path :path}]
  (folders/show-problems! problems (when (and problem problem-path line)
                                     {(files/absolute-path root-directory problem-path) [{:line line :message problem :source maker-name}]}))
  (common/post-window! session id
                       (if problem
                         {:error (str problem
                                      (when problem-path (str " (" problem-path (when line (str ", line " line)) ")"))
                                      (when (and missing? setting)
                                        (str " Install " maker-name ", or say where it is in the setting codecloud." setting ".")))}
                         {:url (panels/webview-uri panel (api/file-uri model-path))})))

(defn- keep-building!
  "Until the window lets go of it."
  [{:keys [host root-directory] :as session} {:keys [id source] :as window} maker]
  (let [folder (models-folder host)
        model-path (path/join folder (str (files/content-key (str root-directory "\n" source)) ".glb"))
        problems (folders/problem-list)
        ;; Takes the words out of VS Code's status bar.
        built! (atom (constantly nil))
        building (workshop/open {:command (makers/command (assoc maker :program (program-path maker))
                                                          {:runner-path (api/uri-path (api/child-uri (:extension-uri host) "runners" (:runner maker "")))
                                                           :folder root-directory
                                                           :script-path (files/absolute-path root-directory source)
                                                           :model-path model-path})
                                 :directory root-directory
                                 :script source
                                 :on-build (fn []
                                             (@built!)
                                             (prompts/status-message-while! (str (:maker-name maker) " is building " (source/file-name source))
                                                                            (js/Promise. (fn [fulfill] (reset! built! fulfill)))))
                                 :on-answer (fn [answer]
                                              (@built!)
                                              (show-answer! session window maker model-path problems answer))})
        watcher (folders/watch! root-directory "**/*" #(workshop/saved! building (files/relative-path root-directory %)))]
    (.mkdirSync fs folder #js {:recursive true})
    (common/follow-window! session id (api/disposable #(do (@built!)
                                                           (workshop/close! building)
                                                           (api/dispose! [watcher problems]))))
    (workshop/build! building)))

(defn- show-file!
  "And again whenever the file changes."
  [{:keys [panel root-directory] :as session} {:keys [id source]}]
  (let [file-path (files/absolute-path root-directory source)
        settle-milliseconds 150
        send! #(common/post-window! session id {:url (panels/webview-uri panel (api/file-uri file-path))})]
    (common/follow-window! session id (folders/watch! (path/dirname file-path) (path/basename file-path)
                                                      (fn [_changed] (common/debounce! session [:window id] settle-milliseconds send!))))
    (send!)))

(defn- load-as-listed! [{:keys [root-directory state] :as session} {:keys [id source] :as window} models]
  (let [listed (some #(when (= source (:file %)) %) models)
        maker (makers/maker-of (or listed {:file source}))]
    (cond
      (not (files/path-exists? (files/absolute-path root-directory source)))
      (common/post-window! session id {:error (str "No file at " source)})

      (makers/model-file? source) (show-file! session window)

      (nil? maker)
      (common/post-window! session id {:error "CodeCloud knows no program that makes a model of it. Name one as its :run in the cloud file."})

      :else (task/then (allowed! session maker source)
                       (fn [allowed?]
                         ;; The window may have closed meanwhile.
                         (when (and allowed? (get-in @state [:windows id]))
                           (keep-building! session window maker)))))))

(defn load!
  "A view that comes back after a reload asks before the cloud file, which
  names the models' programs, has been read."
  [session {:keys [id] :as window}]
  (-> (common/once-read session :configuration)
      (task/then (fn [{:keys [models]}] (load-as-listed! session window models)))
      (task/recover (fn [error] (common/post-window! session id {:error (task/error-text error)})))))
