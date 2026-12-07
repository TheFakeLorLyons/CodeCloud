(ns codecloud.vscode.api
  "The VS Code API slice CodeCloud uses, as functions over Clojure data,
  split by area under codecloud.vscode.api. Only these namespaces touch
  the vscode module. This one holds the module, VS Code's folder and
  version, disposables, files, URIs, and positions, commands, and the MCP
  servers VS Code's own agents are offered.")

(def ^js vscode (js/require "vscode"))

(defn app-root
  "The folder VS Code runs from, where its own modules are."
  []
  (.. vscode -env -appRoot))

(defn vscode-version []
  (.-version vscode))

(defn disposable
  "A VS Code disposable that runs `dispose!` once."
  [dispose!]
  (let [Disposable (.-Disposable vscode)]
    (Disposable. dispose!)))

(defn dispose!
  "Disposes every disposable given, skipping nils."
  [disposables]
  (doseq [^js item disposables]
    (when item (.dispose item))))

(defn file-uri [file-path]
  (.file (.-Uri vscode) file-path))

(defn uri-path [^js uri]
  (.-fsPath uri))

(defn on-disk?
  "True when a URI names a file that Node can read directly."
  [^js uri]
  (= "file" (.-scheme uri)))

(defn child-uri [^js base & segments]
  (.apply (.. vscode -Uri -joinPath) nil (into-array (cons base segments))))

(defn position
  "A position at `line` and `column` counted from one, as an editor shows
  them."
  [line column]
  (let [Position (.-Position vscode)]
    (Position. (max 0 (dec line)) (max 0 (dec column)))))

(defn zero-based-position
  "A position at `line` and `column` counted from zero, as VS Code's
  language features take them."
  [line column]
  (let [Position (.-Position vscode)]
    (Position. line column)))

(defn register-command! [command-id handler]
  (.registerCommand (.-commands vscode) command-id (fn [& arguments] (apply handler arguments))))

(defn execute-command [command-id & arguments]
  (let [^js commands (.-commands vscode)]
    (.apply (.-executeCommand commands) commands (into-array (cons command-id arguments)))))

(defn set-context! [context-key value]
  (execute-command "setContext" context-key value))

;; VS Code's own agents

(defn mcp-servers-supported?
  "True when this VS Code lets extensions offer MCP servers to its agents,
  which it does from 1.101."
  []
  (boolean (some-> vscode .-lm .-registerMcpServerDefinitionProvider)))

(defn offer-mcp-server!
  "Offers VS Code's agents an MCP server under `provider-id`, which
  `describe` returns as {:label :url :headers :version}. Returns
  {:disposable :changed!}, or nil when VS Code cannot take it."
  [provider-id describe]
  (when (mcp-servers-supported?)
    (let [EventEmitter (.-EventEmitter vscode)
          McpHttpServerDefinition (.-McpHttpServerDefinition vscode)
          ^js emitter (EventEmitter.)
          definitions (fn [_cancellation]
                        (if-let [{:keys [label url headers version]} (describe)]
                          #js [(McpHttpServerDefinition. label (.parse (.-Uri vscode) url) (clj->js headers) version)]
                          #js []))
          ^js registration (.registerMcpServerDefinitionProvider (.-lm vscode) provider-id
                                                             #js {:onDidChangeMcpServerDefinitions (.-event emitter)
                                                                  :provideMcpServerDefinitions definitions
                                                                  :resolveMcpServerDefinition (fn [definition _cancellation] definition)})]
      {:disposable (disposable (fn []
                                 (.dispose registration)
                                 (.dispose emitter)))
       :changed! #(.fire emitter)})))
