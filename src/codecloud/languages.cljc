(ns codecloud.languages
  "Language adapters, turning a file's text into codecloud.model.facts.
  Languages without one read as plain text. languages/README.md names
  every part a language has and the tests that hold them together."
  (:require [clojure.string :as string]
            [codecloud.languages.c-family :as c-family]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.clojure :as clojure]
            [codecloud.languages.css :as css]
            [codecloud.languages.html :as html]
            [codecloud.languages.javascript :as javascript]
            [codecloud.languages.manifests :as manifests]
            [codecloud.languages.plain :as plain]
            [codecloud.languages.python :as python]
            [codecloud.languages.shell :as shell]
            [codecloud.model.source :as source]))

(def adapters
  "Each language's reader, a function of the path, the text, and the
  options, which hold the cloud file's :flags and :complection, and
  :parse-tree for the languages read through a syntax tree, with the
  :resolvers its imports name, each one codecloud.model.resolution knows."
  {:clojure {:read clojure/read-namespace
             :resolvers #{:javascript :java-class :path :python-module :clojure-namespace}}
   :python {:read python/read-python :resolvers #{:python}}
   :javascript {:read (partial javascript/read-script :javascript) :resolvers #{:javascript}}
   :typescript {:read (partial javascript/read-script :typescript) :resolvers #{:javascript}}
   :css {:read css/read-style-sheet :resolvers #{:css}}
   :html {:read html/read-page :resolvers #{:html :javascript}}
   :shell {:read shell/read-script :resolvers #{:path :python-module :clojure-namespace}}
   :c {:read (partial c-family/read-file :c) :resolvers #{:c-include :cpp-module}}
   :cpp {:read (partial c-family/read-file :cpp) :resolvers #{:c-include :cpp-module}}})

(defn with-companions
  "File facts with what the C family adapter settles across files, each
  file's role and the file each header or module interface sits beside."
  [file-facts]
  (c-family/with-companions file-facts))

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
  "Why a readable file is left out, as :binary, :too-large, or :minified,
  by name or by lines averaging hundreds of characters, or nil."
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
           (> (/ (count text) (inc (newline-count text))) minified-average)) :minified
      :else nil)))

(defn- guarded-read
  "Facts from `read-file`, or plain facts with a :parse-error when the
  adapter fails, so one file never stops a whole cloud."
  [read-file language-id path text options]
  (try
    (read-file path text options)
    (catch #?(:clj Exception :cljs :default) error
      (assoc (plain/read-plain language-id path text options)
             :parse-error {:message (str "Could not analyze this file: " (or (ex-message error) error))}))))

(defn analyze-file
  "Facts of the file at `path`, or nil when left out. `options` carry
  :flags, :complection, and :parse-tree, which the host passes once
  tree-sitter has loaded."
  [path text options]
  (let [file-name (source/file-name path)
        language (catalog/language-for path (first-line text))]
    (cond
      (skip-reason path text) nil
      (contains? manifests/file-names file-name) (manifests/read-manifest path file-name text)
      (and (nil? language) (catalog/extensionless? path)) nil
      :else (let [language-id (:id language :plain)
                  read-file (get-in adapters [language-id :read] (partial plain/read-plain language-id))]
              (guarded-read read-file language-id path text options)))))
