(ns codecloud.vscode.session.command-messages
  "Page commands. A VS Code command runs with the file open beside the
  cloud, which then returns to the front. A command line runs in a
  terminal."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.api.terminals :as terminals]
            [codecloud.vscode.session.common :as common]
            ["path" :as path]))

(defn- run-in-editor! [{:keys [panel root-directory] :as session} {:keys [title command args path line column]}]
  (-> (editors/show-text-document! (path/join root-directory path) line column (panels/panel-view-column panel))
      (task/then (fn [_]
                   (if (some? args)
                     (api/execute-command command (clj->js args))
                     (api/execute-command command))))
      (task/then (fn [_] (panels/reveal-panel! panel)))
      (task/recover (fn [error]
                      (panels/reveal-panel! panel)
                      (common/post-notice! session (str (or title command) " did not run: " (task/error-text error)))))))

(defn- run-in-terminal! [{:keys [root-directory]} {:keys [title shell path line]}]
  (let [terminal (terminals/create-terminal title root-directory)]
    (terminals/send-to-terminal! terminal
                                 (page-commands/command-line shell {:file (path/join root-directory path)
                                                                    :relative-file path
                                                                    :line line})
                                 true)
    (terminals/show-terminal! terminal)))

(defmethod common/handle-message :view/run-page-command [session {:keys [shell] :as page-command}]
  (if shell
    (run-in-terminal! session page-command)
    (run-in-editor! session page-command)))

(defn- palette-label
  "As VS Code's command palette writes it."
  [{:keys [command title category]}]
  (cond
    (and category title) (str category ": " title)
    title title
    :else command))

(defn- command-items []
  (->> (vscode-extensions/contributed-commands)
       (reduce (fn [items {:keys [command] :as contributed}]
                 (if (contains? items command)
                   items
                   (assoc items command {:label (palette-label contributed)
                                         :description command
                                         :value command})))
               {})
       vals
       (sort-by (comp string/lower-case :label))))

(def ^:private calva-project-args
  "Spare Calva's menus of project roots and types."
  {:connectSequence {:name "${projectType}" :projectType "${projectType}" :projectRootPath ["${folder}"]}})

(def ^:private featured
  "Commands offered ahead of the palette, by id, or for Clay by title.
  :places are languages, :sky, and :folder. :args may use
  `folder-variables`."
  [{:id "codecloud.loadFileWithRequires" :places #{:clojure}}
   {:id "calva.loadFile" :places #{:clojure}}
   {:id "calva.runCustomREPLCommand" :places #{:clojure}}
   {:extension "betterthantomorrow.calva-power-tools" :titled #"(?i)\bclay\b" :places #{:clojure}}
   {:id "quarto.preview" :places #{:quarto}}
   {:id "calva.jackIn" :places #{:sky :folder} :args calva-project-args}
   {:id "calva.connect" :places #{:sky :folder} :args calva-project-args}])

(def ^:private project-types
  "The file that marks each of Calva's project types, in order of preference."
  [["deps.edn" "deps.edn"] ["project.clj" "Leiningen"] ["shadow-cljs.edn" "shadow-cljs"] ["bb.edn" "babashka"]])

(defn- folder-variables
  "${folder}, ${relativeFolder}, and ${projectType}, the last only when known."
  [{:keys [root-directory]} folder]
  (let [full-path (path/join root-directory folder)]
    {"folder" full-path
     "relativeFolder" (if (string/blank? folder) "." folder)
     "projectType" (some (fn [[marker kind]] (when (files/path-exists? (path/join full-path marker)) kind)) project-types)}))

(defn featured-commands
  "[{:title :command :places}], those installed extensions have."
  []
  (let [contributed (vals (into {} (map (juxt :command identity)) (vscode-extensions/contributed-commands)))
        matches? (fn [{:keys [id extension titled]} {:keys [command] :as candidate}]
                   (if id
                     (= id command)
                     (and (= extension (:extension candidate))
                          (re-find titled (palette-label candidate)))))]
    (vec (for [{:keys [places args] :as wanted} featured
               candidate (sort-by palette-label (filter #(matches? wanted %) contributed))]
           (cond-> {:title (palette-label candidate) :command (:command candidate) :places places}
             args (assoc :args args))))))

(defn pick-for-editor!
  "For when no cloud is in front."
  []
  (let [file-path (:path (editors/active-editor-view))]
    (task/then (prompts/quick-pick (command-items) (if file-path
                                                     (str "A command to run for " (path/basename file-path))
                                                     "A command to run"))
               (fn [command]
                 (when command
                   (api/execute-command command))))))

(defmethod common/handle-message :view/run-command [session {:keys [title command args folder]}]
  ;; When the folder can't fill the args, the command asks, as from the
  ;; palette.
  (-> (if-let [filled (when (and args folder) (page-commands/with-variables args (folder-variables session folder)))]
        (api/execute-command command (clj->js filled))
        (api/execute-command command))
      (task/recover (fn [error]
                      (common/post-notice! session (str (or title command) " did not run: " (task/error-text error)))))))

(defmethod common/handle-message :view/pick-page-command [session {:keys [path] :as place}]
  (task/then (prompts/quick-pick (command-items) (str "A command to run for " (path/basename path)))
             (fn [command]
               (when command
                 (run-in-editor! session (assoc place :command command))))))
