(ns codecloud.vscode.api.extensions
  "What the installed extensions contribute, and Calva's API."
  (:require [codecloud.vscode.api :as api]
            ["path" :as path]))

(def ^:private calva-id "betterthantomorrow.calva")

(defn- installed []
  (array-seq (or (some-> api/vscode .-extensions .-all) #js [])))

(defn- contributes
  "From its manifest, or nil."
  [^js extension]
  (some-> extension .-packageJSON .-contributes))

(defn- extension-named [extension-id]
  (.getExtension (.-extensions api/vscode) extension-id))

(defn contributed-commands
  "[{:command :title :category :extension}]."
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
  "[{:id :label :ui-theme :path}]."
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
  "[{:extension-path :declared-languages :declared-grammars}], the entries
  as in the manifest."
  []
  (for [^js extension (installed)
        :let [^js contributed (contributes extension)]
        :when (and contributed (or (array? (.-languages contributed)) (array? (.-grammars contributed))))]
    {:extension-path (.-extensionPath extension)
     :declared-languages (js->clj (if (array? (.-languages contributed)) (.-languages contributed) #js []))
     :declared-grammars (js->clj (if (array? (.-grammars contributed)) (.-grammars contributed) #js []))}))

(defn contributed-paths
  "`point` is a contribution point such as markdown.previewScripts."
  [point]
  (for [^js extension (installed)
        relative (or (some-> (contributes extension) (aget point)) [])
        :when (string? relative)]
    (path/join (.-extensionPath extension) relative)))

(defn on-extensions-change! [handler]
  (.onDidChange (.-extensions api/vscode) (fn [_] (handler))))

(defn calva-installed? []
  (some? (extension-named calva-id)))

(defn calva-active? []
  (boolean (some-> (extension-named calva-id) .-isActive)))

(defn calva-api
  "Resolves to Calva's API, starting Calva if needed, or nil without it."
  []
  (if-let [^js extension (extension-named calva-id)]
    (-> (.activate extension)
        (.then (fn [^js exports] (some-> exports .-v1)))
        (.catch (fn [_error] nil)))
    (js/Promise.resolve nil)))
