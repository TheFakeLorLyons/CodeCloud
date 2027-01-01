(ns codecloud.languages
  "Turns a file's text into codecloud.model.facts, with an adapter for each
  language read in depth. Others read as plain text. languages/README.md
  says how to add one."
  (:require [clojure.string :as string]
            [codecloud.languages.c.read :as c]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.clojure.read :as clojure]
            [codecloud.languages.cpp.read :as cpp]
            [codecloud.languages.css.read :as css]
            [codecloud.languages.html.read :as html]
            [codecloud.languages.java.read :as java]
            [codecloud.languages.javascript.read :as javascript]
            [codecloud.languages.plain :as plain]
            [codecloud.languages.python.read :as python]
            [codecloud.languages.r.read :as r]
            [codecloud.languages.runs :as runs]
            [codecloud.languages.rust.read :as rust]
            [codecloud.languages.shell.read :as shell]
            [codecloud.languages.typescript.read :as typescript]
            [codecloud.model.source :as source]))

(def adapters
  "{language-id adapter}, each from the read.cljc in its language's folder. An
  adapter holds:

  :read       (fn [path text options]) giving codecloud.model.facts. `options`
              hold :flags, :complection, and :parse-tree
  :link       (fn [file-facts manifests settings]) giving the facts it
              changes, for what files say of one another. See `linked`
  :manifests  {file-name (fn [text])} for project files that guide imports,
              each giving a map with a :kind
  :index      (fn [index]) giving what its resolvers need added to
              codecloud.model.resolution's index
  :resolvers  {resolver (fn [index path import])} giving a path, or
              [{:path :names}] when an import may reach several. Imports name
              their resolver, and may name another language's

  Only :read is required."
  {:clojure clojure/adapter
   :python python/adapter
   :javascript javascript/adapter
   :typescript typescript/adapter
   :css css/adapter
   :html html/adapter
   :shell shell/adapter
   :r r/adapter
   :rust rust/adapter
   :java java/adapter
   :c c/adapter
   :cpp cpp/adapter})

(def manifest-readers
  "{file-name reader} for files that guide imports. They are never pages."
  (into {} (mapcat :manifests) (vals adapters)))

(defn linked
  "Runs each language's :link once every file and manifest is known. It
  runs at every change, so a slow one should keep what an edit leaves
  alone. `settings` are those of the cloud file that `snapshot/build` takes."
  [file-facts manifests settings]
  (let [changed (into {}
                      (for [[language-id own-files] (group-by (comp catalog/loading :language) file-facts)
                            :let [link (get-in adapters [language-id :link])]
                            :when link
                            facts (link own-files manifests settings)]
                        [(:path facts) facts]))]
    (if (empty? changed)
      file-facts
      (mapv #(get changed (:path %) %) file-facts))))

(defn- first-line [text]
  (if-let [newline-index (string/index-of text "\n")]
    (subs text 0 newline-index)
    text))

(defn- newline-count [text]
  (loop [from 0
         found 0]
    (if-let [index (string/index-of text "\n" from)]
      (recur (inc index) (inc found))
      found)))

(defn skip-reason
  ":binary, :too-large, :minified, or nil."
  [path text]
  (let [binary-sample 1024
        largest-text 1000000
        minified-average 300
        smallest-minified 2000]
    (cond
      (string/includes? (subs text 0 (min (count text) binary-sample)) "\u0000") :binary
      (> (count text) largest-text) :too-large
      (re-find #"\.min\.[^/.]+$" path) :minified
      (and (> (count text) smallest-minified)
           (> (/ (count text) (inc (newline-count text))) minified-average)) :minified)))

(defn- guarded-read
  "Plain facts with a :parse-error when the adapter fails, so one file
  never stops a cloud."
  [read-file language-id path text options]
  (try
    (read-file path text options)
    (catch #?(:clj Exception :cljs :default) error
      (assoc (plain/read-plain language-id path text options)
             :parse-error {:message (str "Could not analyze this file: " (or (ex-message error) error))}))))

(defn- with-minimap-rows
  "Only for languages with a lexicon. The rest wait for the editor's colors."
  [{:keys [language wrapped-lines] :as facts} text]
  (if (or (catalog/analyzed? language) (catalog/file-type? language))
    (assoc facts :minimap-rows (runs/rows-text language (source/split-lines (source/normalize-text text)) wrapped-lines))
    facts))

(defn analyze-file
  "nil for a file left out. `options` hold :flags, :complection, and
  :parse-tree once tree-sitter has loaded."
  [path text options]
  (let [file-name (source/file-name path)
        language (catalog/language-for path (first-line text))]
    (cond
      (skip-reason path text) nil
      (contains? manifest-readers file-name) {:path path :manifest ((get manifest-readers file-name) text)}
      (and (nil? language) (catalog/extensionless? path)) nil
      :else (let [language-id (:id language :plain)
                  read-file (get-in adapters [language-id :read] (partial plain/read-plain language-id))]
              (with-minimap-rows (guarded-read read-file language-id path text options) text)))))
