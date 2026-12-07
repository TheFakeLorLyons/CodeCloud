(ns codecloud.vscode.language-declarations
  "Languages, grammars, and file associations read from the manifests of the
  extensions VS Code runs, each contribution {:extension-path
  :declared-languages :declared-grammars} with string keys."
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]))

(def ^:private catalog-aliases
  "VS Code's ids for languages the catalog names otherwise."
  {"shellscript" :shell "javascriptreact" :javascript "typescriptreact" :typescript "jsonc" :json})

(def ^:private left-out-languages
  "VS Code's languages whose files CodeCloud leaves out: text that holds no
  source, and CodeCloud's own cloud files."
  #{"plaintext" "log" "ignore" "code-text-binary" "search-result" "git-commit" "git-rebase" "codecloud"})

(defn catalog-id
  "The catalog's id for VS Code's language `vscode-id`, or nil."
  [vscode-id]
  (or (get catalog-aliases vscode-id)
      (let [language-id (keyword vscode-id)]
        (when (contains? catalog/by-id language-id) language-id))))

(defn- single-extension
  "A declared extension such as .zig, bare and in lower case, or nil for
  one spanning dots, such as .d.ts, which the catalog's matching by last
  extension cannot tell."
  [declared]
  (when (string? declared)
    (let [bare (string/replace declared #"^\." "")]
      (when (and (seq bare) (not (string/includes? bare ".")))
        (string/lower-case bare)))))

(defn- merged-declaration
  "A language as declared so far, `known`, with one more extension's
  `declaration` of it, the first label and configuration standing."
  [known extension-path {:strs [id aliases extensions filenames configuration]}]
  {:id id
   :label (or (:label known) (first (filter string? aliases)))
   :extensions (into (or (:extensions known) #{}) (keep single-extension) extensions)
   :file-names (into (or (:file-names known) #{}) (filter string?) filenames)
   :configuration (or (:configuration known)
                      (when (string? configuration) (path/join extension-path configuration)))})

(defn languages
  "The languages `contributions` declare that the catalog lacks, merged by
  id as VS Code merges them, each {:id :label :extensions :file-names
  :configuration}, :configuration an absolute path."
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

(defn line-comment
  "The line comment marker a language configuration's data names, or nil."
  [configuration]
  (let [marker (get-in configuration ["comments" "lineComment"])]
    (cond
      (string? marker) marker
      (string? (get marker "comment")) (get marker "comment"))))

(defn grammars
  "The grammars `contributions` declare by scope name, each {:path
  :language :injections-to}, :path absolute and :language VS Code's id
  for the language the grammar colors, when it colors one."
  [contributions]
  (into {} (for [{:keys [extension-path declared-grammars]} contributions
                 {:strs [language scopeName injectTo] grammar-path "path"} declared-grammars
                 :when (and (string? scopeName) (string? grammar-path))]
             [scopeName {:path (path/join extension-path grammar-path)
                         :language (when (string? language) language)
                         :injections-to (vec (filter string? injectTo))}])))

(defn scope-of
  "The scope name of the grammar coloring VS Code's language `vscode-id`,
  or nil."
  [grammar-table vscode-id]
  (some (fn [[scope-name {:keys [language]}]] (when (= vscode-id language) scope-name))
        (sort-by key grammar-table)))

(defn injections
  "The scope names of the grammars that inject into `scope-name`."
  [grammar-table scope-name]
  (vec (sort (for [[injector {:keys [injections-to]}] grammar-table
                   :when (some #{scope-name} injections-to)]
               injector))))

(defn associations
  "The workspace's files.associations `setting`, from glob to VS Code's
  language id, as [{:pattern :language-id}] for the languages the catalog
  or `declared` hold."
  [setting declared]
  (let [declared-ids (set (map :id declared))]
    (vec (for [[pattern vscode-id] (sort-by key setting)
               :let [language-id (when (string? vscode-id)
                                   (or (catalog-id vscode-id)
                                       (when (contains? declared-ids vscode-id) (keyword vscode-id))))]
               :when (and (string? pattern) language-id)]
           {:pattern pattern :language-id language-id}))))
