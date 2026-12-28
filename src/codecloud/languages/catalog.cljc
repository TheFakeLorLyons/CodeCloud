(ns codecloud.languages.catalog
  "Every kind of file CodeCloud knows: languages, and file types without
  code such as Markdown. Languages VS Code declares join at run time."
  (:require [clojure.string :as string]
            [codecloud.languages.c.look :as c]
            [codecloud.languages.clojure.look :as clojure]
            [codecloud.languages.cpp.look :as cpp]
            [codecloud.languages.csharp.look :as csharp]
            [codecloud.languages.css.look :as css]
            [codecloud.languages.go.look :as go]
            [codecloud.languages.html.look :as html]
            [codecloud.languages.java.look :as java]
            [codecloud.languages.javascript.look :as javascript]
            [codecloud.languages.julia.look :as julia]
            [codecloud.languages.kotlin.look :as kotlin]
            [codecloud.languages.lexicons :as lexicons]
            [codecloud.languages.lua.look :as lua]
            [codecloud.languages.php.look :as php]
            [codecloud.languages.python.look :as python]
            [codecloud.languages.r.look :as r]
            [codecloud.languages.ruby.look :as ruby]
            [codecloud.languages.rust.look :as rust]
            [codecloud.languages.shell.look :as shell]
            [codecloud.languages.typescript.look :as typescript]
            [codecloud.model.source :as source]))

(defn- with-defaults [entry]
  (merge {:file-names #{}
          :shebangs #{}
          :project-markers []
          :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
          :cycles :allowed}
         entry))

(def languages
  "Analyzed ones first, each from the look.cljc in its own folder. A look needs
  an :id, a :label, a short :tag, and :extensions. It can also have:

  :file-names            files that are its own whatever their extension
  :shebangs              programs a script's first line names
  :line-comment          what starts a comment
  :project-markers       files that mark a project's folder
  :words                 what its pages are called. See `with-defaults`
  :cycles                how bad an import loop is: :error, :warning, or
                         :allowed
  :cycle-advice          what such a loop does, and how to break it
  :analyzed?             codecloud.languages has an adapter for it
  :lexicon               colors its code. See codecloud.languages.lexicons
  :names                 how it marks names. See codecloud.languages.names
  :accent                its Oklch color for each sky, at least 0.16 in Oklab
                         from the others, or 0.13 for C#'s. Reds are for
                         cycles and errors
  :family                the language whose colors and layer it shows in
  :loading               the language whose module loading it shares
  :indent                one level, two spaces unless given
  :opens-block           a regex for lines the next is indented under, besides
                         those ending in an open bracket
  :theme-scopes          TextMate scopes for kinds its grammar names its own way
  :editor-ids            VS Code's other ids for it
  :grammar               its tree-sitter grammar in grammars/
  :qualified-names?      definitions are named ns/name
  :explicit-members?     members are only reached through a value, as self.draw
  :sourced-share-names?  scripts sourced by one script see each other's names
  :lisp?                 its code is nested lists"
  (mapv with-defaults
        [clojure/look
         python/look
         javascript/look
         typescript/look
         css/look
         html/look
         shell/look
         c/look
         cpp/look
         java/look
         kotlin/look
         csharp/look
         go/look
         rust/look
         ruby/look
         php/look
         lua/look
         r/look
         julia/look]))

(defn- file-type [id label tag extensions & {:as details}]
  (with-defaults
   (merge {:id id :label label :tag tag :extensions extensions :lexicon lexicons/plain :file-type? true} details)))

(def ^:private plain
  "Any text file, once the viewer chooses to see it."
  (file-type :plain "Text" "txt" #{"txt" "text"}))

(def ^:private file-types
  ":window is the kind of window that shows one rendered."
  [(file-type :markdown "Markdown" "md" #{"md" "markdown"} :window :markdown)
   (file-type :edn "EDN" "edn" #{"edn"} :line-comment ";;" :lexicon (:lexicon clojure/look))
   (file-type :json "JSON" "json" #{"json" "jsonc"} :lexicon (:lexicon javascript/look) :editor-ids #{"jsonc"})
   (file-type :yaml "YAML" "yaml" #{"yaml" "yml"} :line-comment "#")
   (file-type :toml "TOML" "toml" #{"toml"} :line-comment "#")
   (file-type :csv "CSV" "csv" #{"csv" "tsv"})
   (file-type :xml "XML" "xml" #{"xml" "xsd" "xsl" "xslt"} :lexicon (:lexicon html/look))
   (file-type :svg "SVG" "svg" #{"svg"} :window :image :lexicon (:lexicon html/look))
   (file-type :mermaid "Mermaid" "mmd" #{"mmd" "mermaid"} :line-comment "%%")
   plain])

(def generated-file-names
  "Package managers write these, and nobody reads them."
  #{"package-lock.json" "npm-shrinkwrap.json" "pnpm-lock.yaml"})

(def kinds (into languages file-types))

(def by-id (into {} (map (juxt :id identity)) kinds))

(defn- first-claims
  "{name entry}."
  [field entries]
  (reduce (fn [claimed entry]
            (reduce #(if (contains? %1 %2) %1 (assoc %1 %2 entry)) claimed (field entry)))
          {}
          entries))

(def ^:private kinds-by-file-name (first-claims :file-names kinds))

(def ^:private kinds-by-extension (first-claims :extensions kinds))

(defonce ^:private learned-languages
  (atom {:languages {} :associations [] :by-file-name {} :by-extension {}}))

(defn- editor-language [{:keys [id label extensions file-names line-comment]}]
  (let [language-id (keyword id)]
    (with-defaults
     {:id language-id
      :label (or label (name language-id))
      :tag (or (first (sort extensions)) (name language-id))
      :extensions (set extensions)
      :file-names (set file-names)
      :line-comment line-comment
      :editor? true})))

(defn learn-editor-languages!
  "`declared` are {:id :label :extensions :file-names :line-comment}.
  `associations`, {:regex :language-id}, come before extensions, as in VS
  Code."
  ([declared] (learn-editor-languages! declared []))
  ([declared associations]
   (let [entries (map editor-language declared)]
     (reset! learned-languages {:languages (into {} (map (juxt :id identity)) entries)
                                :associations (vec associations)
                                :by-file-name (first-claims :file-names entries)
                                :by-extension (first-claims :extensions entries)}))))

(defn editor-languages []
  (vals (:languages @learned-languages)))

(defn file-associations []
  (:associations @learned-languages))

(defn known-kinds []
  (into kinds (editor-languages)))

(defn language
  "Falls back to plain text."
  [language-id]
  (or (get by-id language-id) (get-in @learned-languages [:languages language-id]) plain))

(defn lexicon-for
  "For codecloud.languages.lexer."
  [language-id]
  (:lexicon (language language-id) lexicons/plain))

(def project-markers (vec (distinct (mapcat :project-markers languages))))

(defn interpreter-of
  "As python for #!/usr/bin/python3, or nil."
  [first-line]
  (when-let [[_ program argument] (re-find #"^#!\s*(\S+)(?:\s+(\S+))?" (or first-line ""))]
    (let [program-name (source/file-name program)
          named (if (= "env" program-name)
                  (if (= "-S" argument)
                    (second (re-find #"^#!\s*\S+\s+-S\s+(\S+)" first-line))
                    argument)
                  program-name)]
      (some-> named (string/replace #"[0-9.]+$" "")))))

(defn language-by-name
  "File associations first, then the catalog, then VS Code's languages. nil
  when unknown."
  [path]
  (let [file-name (source/file-name path)
        extension (source/file-extension path)
        {:keys [associations by-file-name by-extension] learned :languages} @learned-languages]
    (or (some (fn [{:keys [regex language-id]}]
                (when (re-matches regex path)
                  (or (get by-id language-id) (get learned language-id))))
              associations)
        (get kinds-by-file-name file-name)
        (get kinds-by-extension extension)
        (get by-file-name file-name)
        (get by-extension extension))))

(defn language-named
  "The id :cpp for \"C++\" or c++, nil for an unknown name."
  [language-name]
  (let [spelled (string/lower-case (name language-name))]
    (some (fn [{:keys [id label tag]}]
            (when (some #(= spelled %) [(name id) (string/lower-case label) tag]) id))
          (known-kinds))))

(defn language-for
  "By file name, then extension, then shebang."
  [path first-line]
  (or (language-by-name path)
      (let [interpreter (interpreter-of first-line)]
        (some #(when (contains? (:shebangs %) interpreter) %) languages))))

(defn extensionless?
  "May be a script with a shebang."
  [path]
  (let [file-name (source/file-name path)]
    (and (nil? (source/file-extension path))
         (not (string/starts-with? file-name "."))
         (nil? (language-by-name path)))))

(defn language-family
  "Whose colors it shows in."
  [language-id]
  (or (:family (get by-id language-id)) language-id))

(defn loading
  "Whose module loading it shares, and so whose import cycles it can be in."
  [language-id]
  (or (:loading (get by-id language-id)) language-id))

(defn analyzed?
  "An adapter reads it."
  [language-id]
  (boolean (:analyzed? (language language-id))))

(defn file-type? [kind-id]
  (boolean (:file-type? (language kind-id))))

(defn editable?
  "Its files can be edited in the cloud."
  [kind-id]
  (or (analyzed? kind-id) (file-type? kind-id)))

(defn cycle-severity
  ":error, :warning, or :allowed."
  [language-id]
  (:cycles (language language-id)))

(def clojure-platforms
  "Edges of other languages load as `loading` says."
  #{:clj :cljs :cljd :cljr})
