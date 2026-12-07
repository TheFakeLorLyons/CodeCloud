(ns codecloud.vscode.editor-languages
  "Languages VS Code knows beyond CodeCloud's catalog, learned from its
  extensions and file associations, and the grammars coloring their pages."
  (:require [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.io.textmate :as textmate]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.scopes :as scopes]
            [codecloud.model.ignore :as ignore]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.language-declarations :as declarations]))

(defn create
  "The host's grammars, none until `learn!`, run with the WebAssembly at
  `wasm-path`."
  [wasm-path]
  (atom {:wasm-path wasm-path :grammars {} :registry nil :announced #{}}))

(defn- with-line-comment
  "Resolves to `language` with the line comment marker its configuration
  file names."
  [{:keys [configuration] :as language}]
  (if configuration
    (-> (files/read-json-file configuration)
        (task/then #(assoc language :line-comment (declarations/line-comment %)))
        (task/recover (fn [_error] language)))
    (task/resolved language)))

(defn learn!
  "Learns the languages and grammars the extensions VS Code runs declare,
  with the workspace's file associations, so the catalog reads their
  files. Resolves to the languages learned."
  [grammar-state]
  (let [contributions (vscode-extensions/language-contributions)
        declared (declarations/languages contributions)
        associations (for [{:keys [pattern language-id]} (declarations/associations
                                                         (or (configuration/data-setting "files" "associations") {})
                                                         declared)
                           :let [rule (ignore/compile-pattern pattern)]
                           :when rule]
                       {:regex (:regex rule) :language-id language-id})]
    (swap! grammar-state assoc :grammars (declarations/grammars contributions) :registry nil)
    (task/then (task/all (map with-line-comment declared))
               (fn [languages]
                 (catalog/learn-editor-languages! languages (vec associations))
                 languages))))

(defn view-languages
  "The learned languages as the view learns them in turn."
  []
  (vec (for [{:keys [id label extensions file-names line-comment]} (catalog/editor-languages)]
         {:id (name id) :label label :extensions (vec (sort extensions)) :file-names (vec (sort file-names))
          :line-comment line-comment})))

(defn- registry [grammar-state]
  (or (:registry @grammar-state)
      (let [{:keys [wasm-path grammars]} @grammar-state
            created (textmate/registry wasm-path #(get grammars %) #(declarations/injections grammars %))]
        (swap! grammar-state assoc :registry created)
        created)))

(defn syntax-tokens
  "Resolves to the tokens VS Code's grammar for `language-id` gives `text`,
  each [line column length kind], or nil when no grammar colors it. Logs the
  first page each grammar colors and any grammar that fails."
  [grammar-state log! language-id file-path text]
  (let [{:keys [grammars]} @grammar-state
        language (catalog/language language-id)
        scope-name (when (:editor? language) (declarations/scope-of grammars (name language-id)))]
    (if-not scope-name
      (task/resolved nil)
      (-> (textmate/tokens (registry grammar-state) scope-name text scopes/kind-of)
          (task/then (fn [marks]
                       (when-not (contains? (:announced @grammar-state) scope-name)
                         (swap! grammar-state update :announced conj scope-name)
                         (log! (str "VS Code's grammar " scope-name " colors " (:label language) " pages.")))
                       marks))
          (task/recover (fn [error]
                          (log! (str "VS Code's grammar " scope-name " could not color " file-path ": "
                                     (task/error-text error)))
                          nil))))))
