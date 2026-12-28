(ns codecloud.vscode.language-declarations
  "Languages, grammars, and file associations from the manifests of VS
  Code's extensions."
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]))

(def ^:private catalog-aliases
  "Where VS Code's id differs from the catalog's."
  (into {} (for [{:keys [id editor-ids]} catalog/kinds, editor-id editor-ids] [editor-id id])))

(def ^:private left-out-languages
  "Not source, or CodeCloud's own files."
  #{"plaintext" "log" "ignore" "code-text-binary" "search-result" "git-commit" "git-rebase" "codecloud"})

(defn- catalog-id
  "Or nil."
  [vscode-id]
  (or (get catalog-aliases vscode-id)
      (let [language-id (keyword vscode-id)]
        (when (contains? catalog/by-id language-id) language-id))))

(defn- single-extension
  "As zig for .zig. nil for .d.ts, since the catalog goes by the last extension."
  [declared]
  (when (string? declared)
    (let [bare (string/replace declared #"^\." "")]
      (when (and (seq bare) (not (string/includes? bare ".")))
        (string/lower-case bare)))))

(defn- merged-declaration
  "The first label and configuration stand."
  [known extension-path {:strs [id aliases extensions filenames configuration]}]
  {:id id
   :label (or (:label known) (first (filter string? aliases)))
   :extensions (into (or (:extensions known) #{}) (keep single-extension) extensions)
   :file-names (into (or (:file-names known) #{}) (filter string?) filenames)
   :configuration (or (:configuration known)
                      (when (string? configuration) (path/join extension-path configuration)))})

(defn languages
  "[{:id :label :extensions :file-names :configuration}], those the catalog lacks."
  [contributions]
  (vec (vals (reduce (fn [by-id {:keys [extension-path declared-languages]}]
                       (reduce (fn [inner {:strs [id] :as declaration}]
                                 (if (or (not (string? id)) (catalog-id id) (contains? left-out-languages id))
                                   inner
                                   (update inner id merged-declaration extension-path declaration)))
                               by-id
                               declared-languages))
                     {}
                     contributions))))

(defn line-comment [configuration]
  (let [marker (get-in configuration ["comments" "lineComment"])]
    (cond
      (string? marker) marker
      (string? (get marker "comment")) (get marker "comment"))))

(defn grammars
  "{scope-name {:path :language :injections-to}}."
  [contributions]
  (into {} (for [{:keys [extension-path declared-grammars]} contributions
                 {:strs [language scopeName injectTo] grammar-path "path"} declared-grammars
                 :when (and (string? scopeName) (string? grammar-path))]
             [scopeName {:path (path/join extension-path grammar-path)
                         :language (when (string? language) language)
                         :injections-to (filterv string? injectTo)}])))

(defn scope-of [grammar-table vscode-id]
  (some (fn [[scope-name {:keys [language]}]] (when (= vscode-id language) scope-name))
        (sort-by key grammar-table)))

(defn injections
  "Scope names of the grammars that inject into it."
  [grammar-table scope-name]
  (vec (sort (for [[injector {:keys [injections-to]}] grammar-table
                   :when (some #{scope-name} injections-to)]
               injector))))

(defn associations
  "[{:pattern :language-id}] from files.associations."
  [setting declared]
  (let [declared-ids (set (map :id declared))]
    (vec (for [[pattern vscode-id] (sort-by key setting)
               :let [language-id (when (string? vscode-id)
                                   (or (catalog-id vscode-id)
                                       (when (contains? declared-ids vscode-id) (keyword vscode-id))))]
               :when (and (string? pattern) language-id)]
           {:pattern pattern :language-id language-id}))))
