(ns codecloud.vscode.cloud-context
  "What the hub's cloud tools read: the open cloud used last, or the
  workspace read in the background."
  (:require [codecloud.io.analyzer :as analyzer]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.config :as config]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.session.common :as session-common]
            ["path" :as path]))

(defn create []
  (atom nil))

(defn- read-snapshot
  "Waits for the first reading, up to a while."
  [{:keys [state]}]
  (let [patience-milliseconds 60000]
    (if-let [snapshot (:working-snapshot @state)]
      (task/resolved snapshot)
      (js/Promise.
       (fn [fulfill reject]
         (let [watch-key (gensym "agent-snapshot")
               timer (js/setTimeout (fn []
                                      (remove-watch state watch-key)
                                      (reject (js/Error. "The cloud is still reading the codebase. Ask again in a moment.")))
                                    patience-milliseconds)]
           (add-watch state watch-key
                      (fn [_key _reference _previous current]
                        (when-let [snapshot (:working-snapshot current)]
                          (js/clearTimeout timer)
                          (remove-watch state watch-key)
                          (fulfill snapshot))))))))))

(defn- session-context [{:keys [carets]} {:keys [cloud-file root-directory state] :as open-session}]
  (task/then (read-snapshot open-session)
             (fn [snapshot]
               (let [{:keys [configuration focus visible?]} @state]
                 {:snapshot snapshot
                  :cloud-name (clouds/cloud-name cloud-file)
                  :root root-directory
                  :workspace-roots (folders/workspace-folder-paths)
                  :named-views (or (:views configuration) {})
                  :focus focus
                  :open? true
                  :visible? visible?
                  :carets @carets
                  :read-text (session-common/text-reader open-session)}))))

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
                   {:snapshot snapshot
                    :cloud-name (if cloud-file (clouds/cloud-name cloud-file) (path/basename root))
                    :root root
                    :workspace-roots (folders/workspace-folder-paths)
                    :named-views (or (:views configuration) {})
                    :focus nil
                    :open? false
                    :visible? false
                    :carets @carets
                    :read-text (session-common/text-reader {:root-directory root})})))
    (task/resolved nil)))

(defn current
  "nil with no folder open."
  [{:keys [sessions active-session] :as host}]
  (if-let [open-session (or @active-session (first (mapcat val @sessions)))]
    (session-context host open-session)
    (background-context host)))
