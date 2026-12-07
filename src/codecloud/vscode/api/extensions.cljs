(ns codecloud.vscode.api.extensions
  "The installed extensions: what their manifests contribute, such as
  commands, languages, color themes, and files for previews, whether one
  runs, and Calva's API."
  (:require [codecloud.vscode.api :as api]
            ["path" :as path]))

(def ^:private calva-id "betterthantomorrow.calva")

(defn- installed
  "Every installed extension."
  []
  (array-seq (or (some-> api/vscode .-extensions .-all) #js [])))

(defn- contributes
  "What `extension`'s manifest contributes, or nil."
  [^js extension]
  (some-> extension .-packageJSON .-contributes))

(defn- extension-named [extension-id]
  (.getExtension (.-extensions api/vscode) extension-id))

(defn contributed-commands
  "Every command the installed extensions contribute, as {:command :title
  :category :extension}, a title or category given as {:value} read as
  its value."
  []
  (let [text (fn [value] (if (string? value) value (some-> ^js value .-value)))]
    (for [^js extension (installed)
          :let [contributed (some-> (contributes extension) .-commands)]
          ^js entry (cond (array? contributed) (array-seq contributed)
                          (some? contributed) [contributed]
                          :else [])
          :when (string? (.-command entry))]
      {:command (.-command entry)
       :title (text (.-title entry))
       :category (text (.-category entry))
       :extension (.-id extension)})))

(defn theme-contributions
  "Every color theme the installed extensions contribute, as {:id :label
  :ui-theme :path}, :path being the theme file's absolute path."
  []
  (for [^js extension (installed)
        :let [^js themes (some-> (contributes extension) .-themes)]
        :when (array? themes)
        ^js theme (array-seq themes)
        :when (string? (.-path theme))]
    {:id (.-id theme)
     :label (.-label theme)
     :ui-theme (.-uiTheme theme)
     :path (path/join (.-extensionPath extension) (.-path theme))}))

(defn language-contributions
  "Each running extension's {:extension-path :declared-languages
  :declared-grammars}, the entries as its manifest holds them, with string
  keys."
  []
  (for [^js extension (installed)
        :let [^js contributed (contributes extension)]
        :when (and contributed (or (array? (.-languages contributed)) (array? (.-grammars contributed))))]
    {:extension-path (.-extensionPath extension)
     :declared-languages (js->clj (if (array? (.-languages contributed)) (.-languages contributed) #js []))
     :declared-grammars (js->clj (if (array? (.-grammars contributed)) (.-grammars contributed) #js []))}))

(defn contributed-paths
  "The absolute path of each file installed extensions contribute under
  `point` of their manifests, such as markdown.previewScripts."
  [point]
  (for [^js extension (installed)
        relative (or (some-> (contributes extension) (aget point)) [])
        :when (string? relative)]
    (path/join (.-extensionPath extension) relative)))

(defn on-extensions-change!
  "Calls `handler` as extensions install, uninstall, or change. Returns a
  disposable."
  [handler]
  (.onDidChange (.-extensions api/vscode) (fn [_] (handler))))

(defn calva-installed? []
  (some? (extension-named calva-id)))

(defn calva-active?
  "True while Calva runs."
  []
  (boolean (some-> (extension-named calva-id) .-isActive)))

(defn calva-api
  "Resolves to the first version of Calva's extension API, starting Calva
  when it waits, or to nil without Calva."
  []
  (if-let [^js extension (extension-named calva-id)]
    (-> (.activate extension)
        (.then (fn [^js exports] (some-> exports .-v1)))
        (.catch (fn [_error] nil)))
    (js/Promise.resolve nil)))
