(ns codecloud.vscode.api
  "The part of VS Code's API that CodeCloud uses, over Clojure data. Only
  this namespace and those under it touch the vscode module.")

(def ^js vscode (js/require "vscode"))

(defn app-root
  "Where VS Code's own modules are."
  []
  (.. vscode -env -appRoot))

(defn vscode-version []
  (.-version vscode))

(defn disposable
  "Runs `dispose!` once."
  [dispose!]
  (let [Disposable (.-Disposable vscode)]
    (Disposable. dispose!)))

(defn dispose!
  "Skips nils."
  [disposables]
  (doseq [^js item disposables]
    (when item (.dispose item))))

(defn file-uri [file-path]
  (.file (.-Uri vscode) file-path))

(defn parsed-uri [uri-text]
  (.parse (.-Uri vscode) uri-text true))

(defn uri-path [^js uri]
  (.-fsPath uri))

(defn on-disk?
  "Node can read it."
  [^js uri]
  (= "file" (.-scheme uri)))

(defn child-uri [^js base & segments]
  (.apply (.. vscode -Uri -joinPath) nil (into-array (cons base segments))))

(defn position
  "`line` and `column` count from one."
  [line column]
  (let [Position (.-Position vscode)]
    (Position. (max 0 (dec line)) (max 0 (dec column)))))

(defn zero-based-position [line column]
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
  "Since VS Code 1.101."
  []
  (boolean (some-> vscode .-lm .-registerMcpServerDefinitionProvider)))

(defn offer-mcp-server!
  "`describe` returns {:label :url :headers :version}. Returns {:disposable
  :changed!}, or nil when VS Code can't take it."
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
