(ns codecloud.vscode.capabilities
  "VS Code's features, and those its extensions add, by intent. Each
  resolves to nil where VS Code cannot help, and the cloud falls back on its
  own way. Other hosts, such as the harness, answer the same intents."
  (:require [codecloud.io.task :as task]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.editor-languages :as editor-languages]
            [codecloud.vscode.language-answers :as language-answers]
            ["path" :as path]))

(def intents
  "The intents the view may ask that VS Code answers, through the language
  features and grammars its extensions provide."
  #{:file-symbols :semantic-tokens :syntax-tokens :hover :definition :references})

(defn markdown-html
  "`text` rendered as VS Code's Markdown preview renders it, with the
  markdown-it plugins extensions contribute, or nil."
  [text]
  (-> (task/resolved nil)
      (task/then (fn [_] (api/execute-command "markdown.api.render" text)))
      (task/then #(when (string? %) %))
      (task/recover (constantly nil))))

(defn- asked-now
  "What VS Code answers of `intent` about the file at `uri` at position
  `at`, or nil."
  [root-directory intent uri at]
  (-> (task/resolved nil)
      (task/then
       (fn [_]
         (case intent
           :file-symbols (task/then (api/execute-command "vscode.executeDocumentSymbolProvider" uri)
                                    #(when (seq %) (language-answers/symbols % editors/symbol-kind-name)))
           :semantic-tokens (task/then (task/all [(api/execute-command "vscode.provideDocumentSemanticTokensLegend" uri)
                                                  (api/execute-command "vscode.provideDocumentSemanticTokens" uri)])
                                       (fn [[legend packed]] (when (and legend packed) (language-answers/tokens legend packed))))
           :hover (task/then (api/execute-command "vscode.executeHoverProvider" uri (at))
                             #(when-let [markdown (language-answers/hover-markdown %)]
                                (task/then (markdown-html markdown) (fn [html] (when html {:html html})))))
           :definition (task/then (api/execute-command "vscode.executeDefinitionProvider" uri (at))
                                  #(when (seq %) (language-answers/location root-directory (first %))))
           :references (task/then (api/execute-command "vscode.executeReferenceProvider" uri (at))
                                  #(when (seq %) (mapv (partial language-answers/location root-directory) %)))
           nil)))
      (task/recover (constantly nil))))

(defn- answered-in-time
  "Resolves to what `ask` resolves to, asking again after each of `pauses`
  while it resolves to nil."
  [ask pauses]
  (task/then (ask)
             (fn [value]
               (if (or (some? value) (empty? pauses))
                 value
                 (task/then (task/pause (first pauses)) (fn [_] (answered-in-time ask (rest pauses))))))))

(defn- syntax-tokens
  "What VS Code's grammar for `language` makes of the file at `file-path`,
  its unsaved changes included."
  [{:keys [grammar-state log!]} language file-path]
  (-> (documents/open-document file-path)
      (task/then #(editor-languages/syntax-tokens grammar-state log! language file-path (documents/document-text %)))
      (task/recover (constantly nil))))

(defn answer
  "What VS Code answers for `intent` about `path`, relative to
  `root-directory`, at zero-based `line` and `column`, or nil. Symbols and
  semantic tokens are retried a few times, as language servers read late."
  [{:keys [root-directory] :as context} intent {file :path :keys [line column language]}]
  (let [file-path (path/resolve root-directory file)
        uri (api/file-uri file-path)
        ask #(asked-now root-directory intent uri (fn [] (api/zero-based-position line column)))
        retry-pauses [2000 8000 20000]]
    (cond
      (= :syntax-tokens intent) (syntax-tokens context language file-path)
      (contains? #{:file-symbols :semantic-tokens} intent) (answered-in-time ask retry-pauses)
      :else (ask))))
