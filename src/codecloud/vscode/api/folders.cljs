(ns codecloud.vscode.api.folders
  "Workspace folders and their files, watched for changes, with git's
  view of them and the problems language tools report."
  (:require [codecloud.vscode.api :as api]))

(defn workspace-folder-paths []
  (mapv #(api/uri-path (.-uri ^js %)) (or (.. api/vscode -workspace -workspaceFolders) #js [])))

(defn workspace-folder-path-of [file-path]
  (some-> (.getWorkspaceFolder (.-workspace api/vscode) (api/file-uri file-path)) .-uri .-fsPath))

(defn find-files
  "Resolves to the paths of workspace files matching `glob`."
  [glob exclude-glob]
  (.then (.findFiles (.-workspace api/vscode) glob exclude-glob) #(mapv api/uri-path %)))

(defn- watcher-listeners [^js watcher on-change]
  (let [notify (fn [^js uri] (on-change (api/uri-path uri)))]
    [watcher
     (.onDidChange watcher notify)
     (.onDidCreate watcher notify)
     (.onDidDelete watcher notify)]))

(defn watch!
  "Watches files matching `glob` under `directory`, calling `on-change`
  with each changed path. Returns a disposable."
  [directory glob on-change]
  (let [RelativePattern (.-RelativePattern api/vscode)
        parts (watcher-listeners (.createFileSystemWatcher (.-workspace api/vscode)
                                                           (RelativePattern. (api/file-uri directory) glob))
                                 on-change)]
    (api/disposable #(api/dispose! parts))))

(defn watch-workspace!
  "Watches workspace files matching `glob` anywhere. Returns a disposable."
  [glob on-change]
  (let [parts (watcher-listeners (.createFileSystemWatcher (.-workspace api/vscode) glob) on-change)]
    (api/disposable #(api/dispose! parts))))

(defn git-api
  "Resolves to the built-in git extension's API, or nil when that
  extension is missing or turned off."
  []
  (if-let [^js extension (.getExtension (.-extensions api/vscode) "vscode.git")]
    (-> (.activate extension)
        (.then (fn [^js exports] (when (and exports (.-enabled exports)) (.getAPI exports 1))))
        (.catch (fn [_error] nil)))
    (js/Promise.resolve nil)))

(defn git-path [^js git]
  (or (some-> git .-git .-path) "git"))

(defn watch-head!
  "Calls `on-change` whenever the commit checked out changes in a
  repository whose root `holds?` accepts. Returns a disposable."
  [^js git holds? on-change]
  (let [subscriptions (atom [])
        follow! (fn [^js repository]
                  (when (holds? (api/uri-path (.-rootUri repository)))
                    (let [last-head (atom (some-> repository .-state .-HEAD .-commit))]
                      (swap! subscriptions conj
                             (.onDidChange (.-state repository)
                                           (fn []
                                             (let [head (some-> repository .-state .-HEAD .-commit)]
                                               (when (not= head @last-head)
                                                 (reset! last-head head)
                                                 (on-change)))))))))]
    (doseq [repository (array-seq (.-repositories git))]
      (follow! repository))
    (swap! subscriptions conj (.onDidOpenRepository git follow!))
    (api/disposable #(api/dispose! @subscriptions))))

(def ^:private severity-names
  "Problem severities in the order of VS Code's DiagnosticSeverity."
  [:error :warning :information :hint])

(defn- problem-code
  "A problem's code as text, which VS Code gives as a string, a number,
  or an object holding the value with a link to its explanation."
  [code]
  (cond
    (or (string? code) (number? code)) (str code)
    (some? code) (some-> (.-value ^js code) str)
    :else nil))

(defn diagnostics
  "Every problem VS Code knows of in files on disk, by path, each {:line
  :column :end-line :end-column :severity :message :source :code},
  zero-based."
  []
  (into {}
        (keep (fn [^js entry]
                (let [^js uri (aget entry 0)
                      ^js found (aget entry 1)]
                  (when (and (api/on-disk? uri) (pos? (.-length found)))
                    [(.-fsPath uri)
                     (mapv (fn [^js diagnostic]
                             (let [^js span (.-range diagnostic)]
                               {:line (.. span -start -line)
                                :column (.. span -start -character)
                                :end-line (.. span -end -line)
                                :end-column (.. span -end -character)
                                :severity (get severity-names (.-severity diagnostic) :information)
                                :message (.-message diagnostic)
                                :source (.-source diagnostic)
                                :code (problem-code (.-code diagnostic))}))
                           (array-seq found))]))))
        (array-seq (.getDiagnostics (.-languages api/vscode)))))

(defn on-diagnostics-change!
  "Calls `handler` whenever the problems VS Code knows of change."
  [handler]
  (.onDidChangeDiagnostics (.-languages api/vscode) (fn [_event] (handler))))
