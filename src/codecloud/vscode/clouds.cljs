(ns codecloud.vscode.clouds
  "Finds, creates, and opens the cloud for a file."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.config :as config]
            [codecloud.model.source :refer [forward-slashes]]
            [codecloud.model.workspace :as workspace]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.prompts :as prompts]
            ["fs" :as fs]
            ["path" :as path]))

(def view-type
  "The custom editor for *.cld files."
  "codecloud.cloud")

(defn comparison-path
  "Forward slashes, and one letter case where the file system ignores it."
  [file-path]
  (let [forward (forward-slashes file-path)]
    (if (contains? #{"win32" "darwin"} (.-platform js/process)) (string/lower-case forward) forward)))

(defn cloud-name [cloud-file]
  (workspace/cloud-name (forward-slashes cloud-file) config/cloud-file-name))

;; The workspace's cloud files

(defn- refresh-index! [index]
  (task/then (folders/find-files "**/*.cld" "**/node_modules/**")
             (fn [paths] (reset! (:paths index) (vec (sort paths))))))

(defn create-index!
  "{:paths (atom [path]) :ready :disposable}, :ready resolving after the
  first search."
  []
  (let [index {:paths (atom [])}
        pending (atom nil)
        settle-milliseconds 300
        schedule! (fn [_]
                    (js/clearTimeout @pending)
                    (reset! pending (js/setTimeout #(refresh-index! index) settle-milliseconds)))]
    (assoc index
           :ready (task/recover (refresh-index! index) (fn [_error] nil))
           :disposable (folders/watch-workspace! "**/*.cld" schedule!))))

(defn after-first-search
  "The command that wakes the extension runs before any cloud is found."
  [index action]
  (task/then (:ready index) (fn [_] (action))))

(defn cloud-file-for [index file-path]
  (let [by-comparison (into {} (map (juxt comparison-path identity)) @(:paths index))]
    (some-> (workspace/nearest-cloud-file (keys by-comparison) (comparison-path file-path) config/cloud-file-name)
            by-comparison)))

;; Creating a cloud

(defn- file-exists? [file-path]
  (-> (.access (.-promises fs) file-path)
      (task/then (constantly true))
      (task/recover (constantly false))))

(defn- project-directories [directories]
  (task/then (task/all (for [directory directories]
                         (task/then (task/all (for [marker catalog/project-markers]
                                                (file-exists? (str directory "/" marker))))
                                    (fn [found] (when (some true? found) directory)))))
             (fn [found] (set (remove nil? found)))))

(defn- suggested-home
  "The nearest project folder."
  [file-path]
  (let [top (forward-slashes (or (folders/workspace-folder-path-of file-path) (path/dirname file-path)))
        target (forward-slashes file-path)]
    (task/then (project-directories (workspace/ancestor-directories top target))
               (fn [project-folders] (workspace/cloud-home top target project-folders)))))

(defn- ensure-cloud-file!
  "Resolves to its path, written from the template when missing."
  [directory]
  (let [cloud-file (path/join directory config/cloud-file-name)]
    (task/then (file-exists? cloud-file)
               (fn [present?]
                 (if present?
                   cloud-file
                   (task/then (files/write-text cloud-file config/cloud-file-template)
                              (constantly cloud-file)))))))

;; Opening a cloud

(defn- relative-arrival [cloud-file {:keys [file-path] :as arrival}]
  (when (and arrival file-path)
    (when-let [relative (files/path-within (path/dirname cloud-file) file-path)]
      (-> arrival (dissoc :file-path) (assoc :path relative)))))

(defn open-cloud!
  "`arrival` is {:file-path :line :text-scale} or nil."
  [{:keys [sessions pending-arrivals deliver-arrival!]} cloud-file arrival view-column]
  (let [cloud-key (comparison-path cloud-file)
        relative (relative-arrival cloud-file arrival)]
    (when relative
      (swap! pending-arrivals assoc cloud-key relative))
    (task/then (editors/open-with! (api/file-uri cloud-file) view-type view-column)
               (fn [_]
                 (when-let [pending (get @pending-arrivals cloud-key)]
                   (when-let [open-sessions (seq (get @sessions cloud-key))]
                     (swap! pending-arrivals dissoc cloud-key)
                     (doseq [session open-sessions]
                       (deliver-arrival! session pending))))))))

(defn create-and-open!
  "Tells the index at once, ahead of the file watcher."
  [{:keys [index] :as host} directory arrival view-column]
  (task/then (ensure-cloud-file! directory)
             (fn [cloud-file]
               (swap! (:paths index) #(vec (sort (distinct (conj % cloud-file)))))
               (task/then (open-cloud! host cloud-file arrival view-column)
                          (constantly cloud-file)))))

(defn- ask-to-create! [host question home arrival view-column]
  (task/then (prompts/info-message question "Create Cloud" "Choose Folder")
             (fn [choice]
               (case choice
                 "Create Cloud" (create-and-open! host home arrival view-column)
                 "Choose Folder" (task/then (prompts/pick-folder home "Create Cloud Here")
                                            (fn [chosen]
                                              (when chosen
                                                (create-and-open! host chosen arrival view-column))))
                 nil))))

(defn offer-new-cloud! [host file-path arrival view-column]
  (task/then (suggested-home file-path)
             (fn [home]
               (ask-to-create! host
                               (str "No cloud covers this file yet. Create " config/cloud-file-name
                                    " in " (path/basename home) "?")
                               home arrival view-column))))

(defn choose-cloud!
  "The only one, one picked from several, or a new one."
  [{:keys [index] :as host} view-column]
  (let [cloud-files @(:paths index)]
    (case (count cloud-files)
      0 (let [folders (folders/workspace-folder-paths)]
          (if (empty? folders)
            (prompts/info-message "Open a folder first; CodeCloud draws the folder's code.")
            (task/then (if (= 1 (count folders))
                         (task/resolved (first folders))
                         (prompts/quick-pick (map (fn [folder] {:label (path/basename folder) :description folder :value folder})
                                                  folders)
                                             "Folder to draw as a cloud"))
                       (fn [folder]
                         (when folder
                           (ask-to-create! host
                                           (str "This workspace has no cloud yet. Create " config/cloud-file-name
                                                " in " (path/basename folder) "?")
                                           folder nil view-column))))))
      1 (open-cloud! host (first cloud-files) nil view-column)
      (task/then (prompts/quick-pick (map (fn [cloud-file]
                                            {:label (cloud-name cloud-file)
                                             :description cloud-file
                                             :value cloud-file})
                                          cloud-files)
                                     "Cloud to open")
                 (fn [cloud-file] (when cloud-file (open-cloud! host cloud-file nil view-column)))))))
