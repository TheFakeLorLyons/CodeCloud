(ns codecloud.fixtures
  "The repositories under test-resources, for the JVM and Node."
  (:require [clojure.string :as string]
            [codecloud.languages :as languages]
            [codecloud.model.config :as config]
            [codecloud.model.snapshot :as snapshot]
            #?(:clj [clojure.java.io :as io])))

(def polyglot-root
  "Several languages, with files every adapter reads and files to leave out."
  "test-resources/polyglot")

(def orchard-root
  "A small Clojure project with a cycle, a file that doesn't parse,
  ClojureScript, .cljc, tests, and a dev namespace."
  "test-resources/orchard")

(defn- relative-path [root full-path]
  (string/replace (subs full-path (inc (count root))) "\\" "/"))

(defn file-texts
  "{relative-path text}."
  [root]
  #?(:clj (into (sorted-map)
                (comp (filter #(.isFile ^java.io.File %))
                      (map (fn [^java.io.File file]
                             [(relative-path root (string/replace (.getPath file) "\\" "/")) (slurp file)])))
                (file-seq (io/file root)))
     :cljs (let [fs (js/require "fs")
                 node-path (js/require "path")]
             (letfn [(walk [directory]
                       (mapcat (fn [entry]
                                 (let [full-path (.join node-path directory entry)]
                                   (if (.isDirectory (.statSync fs full-path))
                                     (walk full-path)
                                     [full-path])))
                               (sort (array-seq (.readdirSync fs directory)))))]
               (into (sorted-map)
                     (map (fn [full-path]
                            [(relative-path root (string/replace full-path "\\" "/"))
                             (.readFileSync fs full-path "utf8")]))
                     (walk root))))))

(defn read-text
  "`path` is relative to the project's root."
  [path]
  #?(:clj (slurp path)
     :cljs (.readFileSync (js/require "fs") path "utf8")))

#?(:cljs
   (defn remove-folder!
  "Retries, since Windows won't delete a file still held. A folder left
  behind fails no test."
     [folder]
     (try
       (.rmSync (js/require "fs") folder #js {:recursive true :force true :maxRetries 10 :retryDelay 100})
       (catch :default _ nil))))

(defn expected
  "What a fixture says of itself."
  [file-name]
  (:value (config/read-edn (read-text (str "test-resources/" file-name)))))

(def tree-sitter-recording
  "tree-sitter's matches for the C and C++ files. The JVM tests read them,
  and the Node tests check them against the grammars."
  "tree-sitter-matches.edn")

(def ^:private recorded-matches
  (delay (expected tree-sitter-recording)))

(defn recorded-parse-tree
  "Stands in for tree-sitter."
  [path]
  (fn [grammar _text _query]
    (get-in @recorded-matches [path grammar] [])))

(defn source-path? [config path]
  ((config/source-path-predicate config) path))

(defn build-snapshot
  "From nothing, where the analyzer starts from its last build."
  [all-facts options]
  (:snapshot (snapshot/build nil all-facts options)))

(defn snapshot-of-texts
  "`texts` is {path text}, in no language that needs a parse tree. `settings`
  are those of a cloud file, and :ignored holds the paths that git ignores."
  [texts & {:keys [ignored] :as settings}]
  (build-snapshot (mapv (fn [[path text]]
                          (cond-> (languages/analyze-file path text {}) (contains? ignored path) (assoc :ignored? true)))
                        texts)
                  (merge settings {:id :working-tree :label "Working tree" :time 0})))

(defn snapshot-of
  "With the default configuration."
  [root]
  (build-snapshot
   (keep (fn [[path text]]
           (when (source-path? config/default-config path)
             (languages/analyze-file path text {:parse-tree (recorded-parse-tree (str root "/" path))})))
         (file-texts root))
   {:id :working-tree :label "Working tree" :time 0}))
