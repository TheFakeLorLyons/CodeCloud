(ns codecloud.vscode.api.panels
  "Webview panels and the custom editor the cloud shows in, and opening
  addresses outside VS Code."
  (:require [clojure.string :as string]
            [codecloud.vscode.api :as api]))

(defn register-custom-editor!
  "Registers `resolve!` for each `view-type` document and its panel.
  Hidden panels keep running, so a cloud keeps its place."
  [view-type resolve!]
  (.registerCustomEditorProvider (.-window api/vscode) view-type
                                 #js {:resolveCustomTextEditor (fn [document panel _cancellation]
                                                                 (resolve! document panel)
                                                                 nil)}
                                 #js {:webviewOptions #js {:retainContextWhenHidden true}
                                      :supportsMultipleEditorsPerDocument true}))

(defn configure-panel!
  "Lets a panel run scripts and load files only from `resource-uris`."
  [^js panel resource-uris]
  (set! (.. panel -webview -options) #js {:enableScripts true
                                          :localResourceRoots (into-array resource-uris)}))

(defn set-panel-html! [^js panel html]
  (set! (.. panel -webview -html) html))

(defn webview-uri [^js panel ^js uri]
  (.toString (.asWebviewUri (.-webview panel) uri)))

(defn csp-source [^js panel]
  (.. panel -webview -cspSource))

(defn reveal-panel! [^js panel]
  (.reveal panel nil false))

(defn show-panel!
  "Brings `panel` into view, leaving the keyboard where it is."
  [^js panel]
  (.reveal panel nil true))

(defn external-uri
  "Resolves to the address reaching `address` from VS Code's window, which
  forwards a local port for a remote workspace. Only the origin goes through
  VS Code, as code-server answers with the origin alone."
  [address]
  (.then (js/Promise.resolve)
         (fn [_]
           (let [^js parsed (js/URL. address)
                 rest-of-address (str (.-pathname parsed) (.-search parsed) (.-hash parsed))]
             (.then (.asExternalUri (.-env api/vscode) (.parse (.-Uri api/vscode) (str (.-origin parsed) "/")))
                    (fn [^js external]
                      (str (string/replace (.toString external true) #"/+$" "") rest-of-address)))))))

(defn open-external! [address]
  (.openExternal (.-env api/vscode) (.parse (.-Uri api/vscode) address)))

(defn open-with-default-editor! [file-path]
  (api/execute-command "vscode.open" (api/file-uri file-path)))

(defn post-message! [^js panel text]
  (.postMessage (.-webview panel) text))

(defn on-panel-message! [^js panel handler]
  (.onDidReceiveMessage (.-webview panel) handler))

(defn on-panel-dispose! [^js panel handler]
  (.onDidDispose panel handler))

(defn on-panel-view-state! [^js panel handler]
  (.onDidChangeViewState panel (fn [_] (handler panel))))

(defn keep-preview-tab!
  "Keeps the tab of the active `panel` showing `document` when it opened as
  a preview, which the next file opened from the explorer would take."
  [^js panel ^js document]
  (let [^js tab (.. api/vscode -window -tabGroups -activeTabGroup -activeTab)
        ^js input (some-> tab .-input)]
    (when (and (.-active panel) tab (.-isPreview tab)
               (instance? (.-TabInputCustom api/vscode) input)
               (= (.toString (.-uri input)) (.toString (.-uri document))))
      (api/execute-command "workbench.action.keepEditor"))))

(defn panel-view-column [^js panel]
  (.-viewColumn panel))

(defn panel-active? [^js panel]
  (.-active panel))

(defn panel-visible? [^js panel]
  (.-visible panel))
