(ns codecloud.languages.catalog
  "The kinds of file CodeCloud knows, shared by host and view: languages,
  and file types without code, such as Markdown, known by name, extension,
  or shebang. Languages VS Code declares join at run time."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private import-words
  {:unit ["module" "modules"] :uses "Imports" :used-by "Imported by"})

(def languages
  "Every known language, those CodeCloud analyzes first. Beside how its
  files are known, an entry can name the :family whose colors it shows
  in and the language whose module :loading it shares, and mark
  :qualified-names? for definitions named with their namespace, as
  ns/name, and :lisp? for code written as nested lists."
  [{:id :clojure :label "Clojure" :tag "clj"
    :extensions #{"clj" "cljs" "cljc" "cljd" "cljr" "bb"}
    :file-names #{} :shebangs #{"bb" "clojure" "clj"}
    :line-comment ";;"
    :project-markers ["deps.edn" "project.clj" "shadow-cljs.edn" "bb.edn" "build.boot"]
    :words {:unit ["namespace" "namespaces"] :uses "Requires" :used-by "Required by"}
    :cycles :error
    :analyzed? true
    :qualified-names? true
    :lisp? true}
   {:id :python :label "Python" :tag "py"
    :extensions #{"py" "pyi" "pyw"}
    :file-names #{} :shebangs #{"python" "pypy"}
    :line-comment "#"
    :project-markers ["pyproject.toml" "setup.py" "setup.cfg"]
    :words import-words
    :cycles :warning
    :analyzed? true}
   {:id :javascript :label "JavaScript" :tag "js"
    :extensions #{"js" "mjs" "cjs" "jsx"}
    :file-names #{} :shebangs #{"node"}
    :line-comment "//"
    :project-markers ["package.json"]
    :words import-words
    :cycles :warning
    :analyzed? true}
   {:id :typescript :label "TypeScript" :tag "ts"
    :extensions #{"ts" "mts" "cts" "tsx"}
    :file-names #{} :shebangs #{"deno" "ts-node" "tsx"}
    :line-comment "//"
    :project-markers ["tsconfig.json"]
    :words import-words
    :cycles :warning
    :analyzed? true
    :family :javascript
    :loading :javascript}
   {:id :css :label "CSS" :tag "css"
    :extensions #{"css" "scss" "sass" "less"}
    :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers []
    :words {:unit ["style sheet" "style sheets"] :uses "Imports" :used-by "Imported by"}
    :cycles :allowed
    :analyzed? true}
   {:id :html :label "HTML" :tag "html"
    :extensions #{"html" "htm" "xhtml"}
    :file-names #{} :shebangs #{}
    :line-comment nil
    :project-markers []
    :words {:unit ["page" "pages"] :uses "Loads" :used-by "Loaded by"}
    :cycles :allowed
    :analyzed? true}
   {:id :shell :label "Shell" :tag "sh"
    :extensions #{"sh" "bash" "zsh" "ksh"}
    :file-names #{".bashrc" ".bash_profile" ".zshrc" ".profile"}
    :shebangs #{"sh" "bash" "zsh" "ksh" "dash" "ash"}
    :line-comment "#"
    :project-markers []
    :words {:unit ["script" "scripts"] :uses "Uses" :used-by "Used by"}
    :cycles :warning
    :analyzed? true}
   {:id :c :label "C" :tag "c"
    :extensions #{"c" "h"}
    :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers ["CMakeLists.txt" "Makefile" "meson.build" "compile_commands.json"]
    :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
    :cycles :allowed
    :analyzed? true
    :syntax-tree? true}
   {:id :cpp :label "C++" :tag "c++"
    :extensions #{"cc" "cpp" "cxx" "c++" "hpp" "hh" "hxx" "h++" "inl" "ipp" "tpp" "cppm" "ixx" "mpp" "cxxm" "ccm" "c++m"}
    :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers ["CMakeLists.txt" "meson.build" "compile_commands.json"]
    :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
    :cycles :allowed
    :analyzed? true
    :syntax-tree? true
    :family :c
    :loading :c}
   {:id :java :label "Java" :tag "java"
    :extensions #{"java"} :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers ["pom.xml" "build.gradle" "build.gradle.kts"]
    :words {:unit ["file" "files"] :uses "Imports" :used-by "Imported by"}
    :cycles :allowed}
   {:id :kotlin :label "Kotlin" :tag "kt"
    :extensions #{"kt" "kts"} :file-names #{} :shebangs #{"kotlin"}
    :line-comment "//"
    :project-markers ["build.gradle.kts" "build.gradle"]
    :words {:unit ["file" "files"] :uses "Imports" :used-by "Imported by"}
    :cycles :allowed}
   {:id :csharp :label "C#" :tag "c#"
    :extensions #{"cs"} :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers []
    :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
    :cycles :allowed}
   {:id :go :label "Go" :tag "go"
    :extensions #{"go"} :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers ["go.mod"]
    :words {:unit ["file" "files"] :uses "Imports" :used-by "Imported by"}
    :cycles :error}
   {:id :rust :label "Rust" :tag "rs"
    :extensions #{"rs"} :file-names #{} :shebangs #{}
    :line-comment "//"
    :project-markers ["Cargo.toml"]
    :words {:unit ["module" "modules"] :uses "Uses" :used-by "Used by"}
    :cycles :allowed}
   {:id :ruby :label "Ruby" :tag "rb"
    :extensions #{"rb" "rake" "gemspec"} :file-names #{"Rakefile" "Gemfile"} :shebangs #{"ruby"}
    :line-comment "#"
    :project-markers ["Gemfile"]
    :words {:unit ["file" "files"] :uses "Requires" :used-by "Required by"}
    :cycles :warning}
   {:id :php :label "PHP" :tag "php"
    :extensions #{"php"} :file-names #{} :shebangs #{"php"}
    :line-comment "//"
    :project-markers ["composer.json"]
    :words {:unit ["file" "files"] :uses "Includes" :used-by "Included by"}
    :cycles :allowed}
   {:id :lua :label "Lua" :tag "lua"
    :extensions #{"lua"} :file-names #{} :shebangs #{"lua" "luajit"}
    :line-comment "--"
    :project-markers []
    :words {:unit ["module" "modules"] :uses "Requires" :used-by "Required by"}
    :cycles :warning}
   {:id :r :label "R" :tag "r"
    :extensions #{"r"} :file-names #{} :shebangs #{"Rscript"}
    :line-comment "#"
    :project-markers ["DESCRIPTION"]
    :words {:unit ["script" "scripts"] :uses "Sources" :used-by "Sourced by"}
    :cycles :allowed}
   {:id :julia :label "Julia" :tag "jl"
    :extensions #{"jl"} :file-names #{} :shebangs #{"julia"}
    :line-comment "#"
    :project-markers ["Project.toml"]
    :words {:unit ["file" "files"] :uses "Includes" :used-by "Included by"}
    :cycles :allowed}])

(defn- file-type
  "A file type's entry, read as a page of its text with no edges."
  [id label tag extensions & {:as details}]
  (merge {:id id :label label :tag tag
          :extensions extensions :file-names #{} :shebangs #{}
          :line-comment nil
          :project-markers []
          :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
          :cycles :allowed
          :file-type? true}
         details))

(def plain
  "What a text file reads as, and a file of a type nothing claims once the
  viewer chooses to see it."
  (file-type :plain "Text" "txt" #{"txt" "text"}))

(def file-types
  "Every known file type. :window names the kind of window that shows one
  rendered."
  [(file-type :markdown "Markdown" "md" #{"md" "markdown"} :window :markdown)
   (file-type :edn "EDN" "edn" #{"edn"} :line-comment ";;")
   (file-type :json "JSON" "json" #{"json" "jsonc"})
   (file-type :yaml "YAML" "yaml" #{"yaml" "yml"} :line-comment "#")
   (file-type :toml "TOML" "toml" #{"toml"} :line-comment "#")
   (file-type :csv "CSV" "csv" #{"csv" "tsv"})
   (file-type :xml "XML" "xml" #{"xml" "xsd" "xsl" "xslt"})
   (file-type :svg "SVG" "svg" #{"svg"} :window :image)
   (file-type :mermaid "Mermaid" "mmd" #{"mmd" "mermaid"} :line-comment "%%")
   plain])

(def generated-file-names
  "Files of a known type that package managers write, which no one reads
  as pages."
  #{"package-lock.json" "npm-shrinkwrap.json" "pnpm-lock.yaml"})

(def kinds (into languages file-types))

(def by-id (into {} (map (juxt :id identity)) kinds))

(defn- first-claims
  "Each name in `field` of `entries`, to the first entry that claims it."
  [field entries]
  (reduce (fn [claimed entry]
            (reduce #(if (contains? %1 %2) %1 (assoc %1 %2 entry)) claimed (field entry)))
          {}
          entries))

(def ^:private kinds-by-file-name (first-claims :file-names kinds))

(def ^:private kinds-by-extension (first-claims :extensions kinds))

(defonce ^:private learned-languages
  (atom {:languages {} :associations [] :by-file-name {} :by-extension {}}))

(defn editor-language
  "The entry of a language VS Code declares and the catalog lacks, given
  as {:id :label :extensions :file-names :line-comment}, marked :editor?
  because VS Code's grammar colors it."
  [{:keys [id label extensions file-names line-comment]}]
  (let [language-id (keyword id)]
    {:id language-id
     :label (or label (name language-id))
     :tag (or (first (sort extensions)) (name language-id))
     :extensions (set extensions)
     :file-names (set file-names)
     :shebangs #{}
     :line-comment line-comment
     :project-markers []
     :words {:unit ["file" "files"] :uses "Uses" :used-by "Used by"}
     :cycles :allowed
     :editor? true}))

(defn learn-editor-languages!
  "Makes the languages VS Code declares beyond the catalog known by id and
  file name. File `associations`, each {:regex :language-id}, decide a
  file's language ahead of any extension, as they do in VS Code."
  ([declared] (learn-editor-languages! declared []))
  ([declared associations]
   (let [entries (map editor-language declared)]
     (reset! learned-languages {:languages (into {} (map (juxt :id identity)) entries)
                                :associations (vec associations)
                                :by-file-name (first-claims :file-names entries)
                                :by-extension (first-claims :extensions entries)}))))

(defn editor-languages
  "The languages VS Code declares that the catalog lacks, as learned."
  []
  (vals (:languages @learned-languages)))

(defn file-associations
  "The file associations learned with VS Code's languages, each {:regex
  :language-id}."
  []
  (:associations @learned-languages))

(defn known-kinds
  "The catalog's kinds and the languages learned from VS Code."
  []
  (into kinds (editor-languages)))

(defn language
  "The entry for `language-id`, the catalog's or a language learned from
  VS Code, with the plain entry for an id neither knows."
  [language-id]
  (or (get by-id language-id) (get-in @learned-languages [:languages language-id]) plain))

(def project-markers
  "Every file name that marks a project's folder, in catalog order."
  (vec (distinct (mapcat :project-markers languages))))

(defn interpreter-of
  "The program a shebang names without directory or version, such as
  \"python\" for #!/usr/bin/python3, or nil."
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
  "The kind of `path`, a language or a file type, judged by its file name
  and extension alone, or nil. A file association decides first, as in VS
  Code, then the catalog, then a language learned from VS Code."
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

(defn language-for
  "The language of the file at `path` whose first line is `first-line`,
  judged by its file name, then its extension, then its shebang, or nil."
  [path first-line]
  (or (language-by-name path)
      (let [interpreter (interpreter-of first-line)]
        (some #(when (contains? (:shebangs %) interpreter) %) languages))))

(defn extensionless?
  "True for a path whose file name has no extension and no known name, as
  scripts run through a shebang often are."
  [path]
  (let [file-name (source/file-name path)]
    (and (nil? (source/file-extension path))
         (not (string/starts-with? file-name "."))
         (nil? (language-by-name path)))))

(defn language-family
  "The language whose colors `language-id` shows in, itself unless its
  entry names another."
  [language-id]
  (or (:family (get by-id language-id)) language-id))

(defn loading
  "The language whose module loading `language-id` shares, and so whose
  import cycles it counts toward, itself unless its entry names another."
  [language-id]
  (or (:loading (get by-id language-id)) language-id))

(defn analyzed?
  "True for a language an adapter reads for imports and definitions, and
  false for one CodeCloud shows as highlighted text alone."
  [language-id]
  (boolean (:analyzed? (language language-id))))

(defn file-type? [kind-id]
  (boolean (:file-type? (language kind-id))))

(defn editable?
  "True for a kind whose files the cloud edits: a language an adapter
  reads, or a file type, whose text needs no adapter."
  [kind-id]
  (or (analyzed? kind-id) (file-type? kind-id)))

(defn cycle-severity
  "How loud an import cycle among files of `language-id` is, one of
  :error, :warning, and :allowed."
  [language-id]
  (:cycles (language language-id)))

(def clojure-platforms
  "The Clojure dialects an edge can load on, each of which refuses a
  cycle. Edges of other languages load as `loading` names."
  #{:clj :cljs :cljd :cljr})
