(ns codecloud.vscode.clouds
  "Finds, creates, and opens the cloud for a file."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.config :as config]
            [codecloud.model.source :refer [forward-slashes]]
            [codecloud.model.tour :as tour]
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

;; The workspace's cloud files and tours, found in one search

(def ^:private indexed-files
  (str "**/*.{cld," (subs tour/file-ending 1) "}"))

(defn- refresh-index! [{:keys [paths tours]}]
  (task/then (folders/find-files indexed-files "**/node_modules/**")
             (fn [found]
               (let [{tour-files true cloud-files false} (group-by tour/tour-path? (sort found))]
                 (reset! paths (vec cloud-files))
                 (when (not= tour-files (seq @tours))
                   (reset! tours (vec tour-files)))))))

(defn create-index!
  "{:paths (atom [path]) :tours (atom [path]) :ready :disposable}, :paths
  being the cloud files, and :ready resolving after the first search."
  []
  (let [index {:paths (atom []) :tours (atom [])}
        pending (atom nil)
        settle-milliseconds 300
        ;; Writing in a file leaves the list as it is. Of a folder that comes
        ;; or goes with files in it, VS Code tells only the folder.
        known? (fn [changed] (some #(string/starts-with? % changed) (concat @(:paths index) @(:tours index))))
        list-changed? (fn [changed]
                        (cond
                          (known? changed) (not (files/path-exists? changed))
                          (or (tour/tour-path? changed) (string/ends-with? changed ".cld")) true
                          :else (and (= "" (path/extname changed)) (files/folder? changed))))
        schedule! (fn [changed]
                    (when (list-changed? changed)
                      (js/clearTimeout @pending)
                      (reset! pending (js/setTimeout #(refresh-index! index) settle-milliseconds))))]
    (assoc index
           :ready (task/recover (refresh-index! index) (fn [_error] nil))
           :disposable (folders/watch-workspace! "**/*" schedule!))))

(defn after-first-search
  "The command that wakes the extension runs before any cloud is found."
  [index action]
  (task/then (:ready index) (fn [_] (action))))

(defn cloud-file-for [index file-path]
  (let [by-comparison (into {} (map (juxt comparison-path identity)) @(:paths index))]
    (some-> (workspace/nearest-cloud-file (keys by-comparison) (comparison-path file-path) config/cloud-file-name)
            by-comparison)))

(defn session-showing
  "The cloud's open tab, the active one when it has several."
  [host cloud-file]
  (let [candidates (get @(:sessions host) (comparison-path cloud-file))
        active @(:active-session host)]
    (if (contains? candidates active) active (first candidates))))

;; Creating a cloud

(defn- project-folder? [directory]
  (some #(files/path-exists? (path/join directory %)) catalog/project-markers))

(defn- suggested-home
  "The nearest project folder."
  [file-path]
  (let [top (forward-slashes (or (folders/workspace-folder-path-of file-path) (path/dirname file-path)))
        target (forward-slashes file-path)]
    (workspace/cloud-home top target (into #{} (filter project-folder?) (workspace/ancestor-directories top target)))))

(defn- ensure-cloud-file!
  "Resolves to its path, written from the template when missing."
  [directory]
  (let [cloud-file (path/join directory config/cloud-file-name)]
    (task/then (if (files/path-exists? cloud-file)
                 (task/resolved nil)
                 (files/write-text cloud-file config/cloud-file-template))
               (constantly cloud-file))))

;; Opening a cloud

(defn- relative-arrival [cloud-file {:keys [file-path] :as arrival}]
  (when (and arrival file-path)
    (when-let [relative (files/path-within (path/dirname cloud-file) file-path)]
      (-> arrival (dissoc :file-path) (assoc :path relative)))))

(defn open-cloud!
  "`arrival` is {:file-path :line :text-scale}, or nil. With :tour?, the
  file is a tour to start."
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

(defn open-lighthouse!
  "In a copy inside `directory`, since an update replaces the extension's own
  files. Keeps what is already there."
  [{:keys [extension-uri] :as host} directory]
  (let [example (api/uri-path (api/child-uri extension-uri "examples" "lighthouse-scene" "blender"))
        copy (path/join directory "lighthouse-scene")]
    (task/then (.cp (.-promises fs) example copy #js {:recursive true :force false})
               (fn [_] (create-and-open! host copy nil nil)))))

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
  (let [home (suggested-home file-path)]
    (ask-to-create! host
                    (str "No cloud covers this file yet. Create " config/cloud-file-name " in " (path/basename home) "?")
                    home arrival view-column)))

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
