(ns codecloud.vscode.api.folders
  "Workspace folders, file watchers, git, and problems."
  (:require [codecloud.vscode.api :as api]))

(defn workspace-folder-paths []
  (mapv #(api/uri-path (.-uri ^js %)) (or (.. api/vscode -workspace -workspaceFolders) #js [])))

(defn workspace-folder-path-of [file-path]
  (some-> (.getWorkspaceFolder (.-workspace api/vscode) (api/file-uri file-path)) .-uri .-fsPath))

(defn find-files [glob exclude-glob]
  (.then (.findFiles (.-workspace api/vscode) glob exclude-glob) #(mapv api/uri-path %)))

(defn- watcher-listeners [^js watcher on-change]
  (let [notify (fn [^js uri] (on-change (api/uri-path uri)))]
    [watcher
     (.onDidChange watcher notify)
     (.onDidCreate watcher notify)
     (.onDidDelete watcher notify)]))

(defn watch!
  "`on-change` takes the changed path."
  [directory glob on-change]
  (let [RelativePattern (.-RelativePattern api/vscode)
        parts (watcher-listeners (.createFileSystemWatcher (.-workspace api/vscode)
                                                           (RelativePattern. (api/file-uri directory) glob))
                                 on-change)]
    (api/disposable #(api/dispose! parts))))

(defn watch-workspace! [glob on-change]
  (let [parts (watcher-listeners (.createFileSystemWatcher (.-workspace api/vscode) glob) on-change)]
    (api/disposable #(api/dispose! parts))))

(defn git-api
  "Resolves to nil when VS Code's git extension is missing or off."
  []
  (if-let [^js extension (.getExtension (.-extensions api/vscode) "vscode.git")]
    (-> (.activate extension)
        (.then (fn [^js exports] (when (and exports (.-enabled exports)) (.getAPI exports 1))))
        (.catch (fn [_error] nil)))
    (js/Promise.resolve nil)))

(defn uri-at-commit
  "Of the file as it was, read-only in the editor. nil without `git`, or
  when it has not opened the file's repository."
  [^js git ^js uri sha]
  (when (some-> git (.getRepository uri))
    (.toGitUri git uri sha)))

(defn git-path [^js git]
  (or (some-> git .-git .-path) "git"))

(defn watch-head!
  "Of repositories whose root `holds?` accepts."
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
  "In VS Code's order."
  [:error :warning :information :hint])

(defn- problem-code
  "VS Code gives a string, a number, or an object with a link."
  [code]
  (cond
    (or (string? code) (number? code)) (str code)
    (some? code) (some-> (.-value ^js code) str)))

(defn diagnostics
  "{path [{:line :column :end-line :end-column :severity :message :source
  :code}]}, zero-based."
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

(defn problem-list
  "Of problems CodeCloud reports itself. Disposing of it takes them away."
  []
  (.createDiagnosticCollection (.-languages api/vscode) "codecloud"))

(defn show-problems!
  "`by-path` is {path [{:line :message :source}]}, each on a whole line,
  counted from one, in place of those shown before."
  [^js problems by-path]
  (let [Diagnostic (.-Diagnostic api/vscode)
        Range (.-Range api/vscode)
        whole-line 1000]
    (.clear problems)
    (doseq [[file-path found] by-path]
      (.set problems (api/file-uri file-path)
            (into-array (for [{:keys [line message source]} found]
                          (let [^js diagnostic (Diagnostic. (Range. (dec line) 0 (dec line) whole-line) message)]
                            (set! (.-source diagnostic) source)
                            diagnostic)))))))

(defn on-diagnostics-change! [handler]
  (.onDidChangeDiagnostics (.-languages api/vscode) (fn [_event] (handler))))
