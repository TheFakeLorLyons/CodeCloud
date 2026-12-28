(ns codecloud.vscode.cloud-context
  "What the hub's cloud tools read: the open cloud used last, or the
  workspace read in the background."
  (:require [codecloud.agents.cloud-tools.tours :as tour-tools]
            [codecloud.io.analyzer :as analyzer]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.config :as config]
            [codecloud.vscode.agent-edits :as agent-edits]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.session.common :as session-common]
            [codecloud.vscode.tours :as tours]
            ["path" :as path]))

(defn create []
  (atom nil))

(defn- files-context
  "What a cloud's folder holds, and how the tools read and write in it."
  [{:keys [index] :as host} root]
  (let [read-text (session-common/text-reader {:root-directory root})
        guide-file (tours/guide-file host)]
    {:root root
     :workspace-roots (folders/workspace-folder-paths)
     :tours (into [] (keep #(files/path-within root %)) @(:tours index))
     :read-text #(if (= tour-tools/guide-path %) (files/read-text guide-file) (read-text %))
     :write-text! (fn [relative-path text]
                    (if ((session-common/unsaved-text-finder root) relative-path)
                      (task/rejected (js/Error. (str relative-path " has unsaved changes in the person's editor. Ask them to save it first.")))
                      (agent-edits/write-text! host (files/absolute-path root relative-path) text)))}))

(defn- session-context [{:keys [carets] :as host} {:keys [cloud-file root-directory state] :as open-session}]
  (task/then (session-common/once-read open-session :working-snapshot)
             (fn [snapshot]
               (let [{:keys [configuration focus visible? tour]} @state]
                 (merge (files-context host root-directory)
                        {:snapshot snapshot
                         :cloud-name (clouds/cloud-name cloud-file)
                         :named-views (or (:views configuration) {})
                         :focus focus
                         :given (some-> tour (select-keys [:path :answers :made]))
                         :open? true
                         :visible? visible?
                         :carets @carets})))))

(defn- background-reading!
  "Resolves to {:snapshot :configuration}. Calls close together share one reading."
  [{:keys [background git extension-uri]} root cloud-file]
  (let [fresh-milliseconds 10000
        now (js/Date.now)
        {:keys [reading started] :as current} (when (= root (:root @background)) @background)]
    (if (and reading (< (- now started) fresh-milliseconds))
      reading
      (let [reader (or (:analyzer current)
                       (analyzer/create-analyzer {:root-directory root
                                                  :git-executable (folders/git-path @git)
                                                  :bundle-directory (api/uri-path (api/child-uri extension-uri "dist"))}))
            reading (-> (if cloud-file (files/read-text cloud-file) (task/resolved nil))
                        (task/then #(analyzer/read-configuration reader %))
                        (task/then (fn [{:keys [config]}]
                                     (task/then (analyzer/analyze-working-tree reader config {:open-text (session-common/unsaved-text-finder root)})
                                                (fn [{:keys [snapshot]}] {:snapshot snapshot :configuration config}))))
                        (task/recover (fn [error]
                                        (swap! background #(when (= root (:root %)) (dissoc % :reading)))
                                        (task/rejected error))))]
        (reset! background {:root root :analyzer reader :reading reading :started now})
        reading))))

(defn- background-context
  "For the cloud of the first workspace folder, else the workspace's first
  cloud, else the folder itself. nil with no folder open."
  [{:keys [index carets] :as host}]
  (if-let [workspace-root (first (folders/workspace-folder-paths))]
    (let [cloud-file (or (clouds/cloud-file-for index (path/join workspace-root config/cloud-file-name))
                         (first @(:paths index)))
          root (if cloud-file (path/dirname cloud-file) workspace-root)]
      (task/then (background-reading! host root cloud-file)
                 (fn [{:keys [snapshot configuration]}]
                   (merge (files-context host root)
                          {:snapshot snapshot
                           :cloud-name (if cloud-file (clouds/cloud-name cloud-file) (path/basename root))
                           :named-views (or (:views configuration) {})
                           :focus nil
                           :open? false
                           :visible? false
                           :carets @carets}))))
    (task/resolved nil)))

(defn current
  "nil with no folder open."
  [{:keys [sessions active-session] :as host}]
  (if-let [open-session (or @active-session (first (mapcat val @sessions)))]
    (session-context host open-session)
    (background-context host)))
