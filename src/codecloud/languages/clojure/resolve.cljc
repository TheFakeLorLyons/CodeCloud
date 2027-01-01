(ns codecloud.languages.clojure.resolve
  "Where namespaces and classes lead."
  (:require [clojure.string :as string]
            [codecloud.model.ns-form :as ns-form]
            [codecloud.model.source :as source]))

;; Namespaces that several pages declare, as in a project and its copy

(defn source-folder
  "The folder that a file's namespace is a path from, \"\" being the topmost.
  nil when it lies elsewhere than where Clojure would look for it."
  [{:keys [path] declared :namespace}]
  (let [path-below (str "/" (source/without-extension path))
        namespace-below (str "/" (ns-form/namespace-path declared))]
    (when (string/ends-with? path-below namespace-below)
      (string/replace-first (subs path-below 0 (- (count path-below) (count namespace-below))) "/" ""))))

(defn fits?
  "Whether a file lies where Clojure would look for its namespace."
  [file]
  (some? (source-folder file)))

(defn shared-namespaces
  "{namespace [{:unit :paths :fits?}]}, the page named for it first, from
  files that each have a :path, a :namespace, and a :unit."
  [files]
  (into {}
        (keep (fn [[declared own-files]]
                (let [by-unit (group-by :unit own-files)]
                  (when (next by-unit)
                    [declared (vec (for [[unit unit-files] (sort-by (fn [[unit]] [(not= declared unit) unit]) by-unit)]
                                     {:unit unit :paths (mapv :path unit-files) :fits? (boolean (some fits? unit-files))}))]))))
        (group-by :namespace (filter :namespace files))))

(defn page-meant
  "The page a file at `path` reaches by a namespace, the nearest where
  Clojure would look for it. nil when only one page declares it."
  [shared path namespace-name]
  (when-let [pages (get shared namespace-name)]
    (let [nearness (fn [{:keys [paths]}] (reduce max (map #(source/shared-folders path %) paths)))]
      (:unit (first (sort-by (comp - nearness) (or (seq (filter :fits? pages)) pages)))))))

(def ^:private class-file #"([^/]+)\.(?:java|kt)$")

(defn index
  "Class files by their own names, since a project may import many classes."
  [{:keys [paths file-facts]}]
  {:class-files (group-by #(second (re-find class-file %)) (filter #(re-find class-file %) paths))
   :shared-namespaces (shared-namespaces file-facts)})

(defn- java-class-target
  "By its package folders, when exactly one file matches."
  [{:keys [class-files]} class-name]
  (let [outer-class (first (string/split class-name #"\$"))
        folders-and-name (string/replace outer-class "." "/")
        ending (str "/" folders-and-name)
        matches (filter #(string/ends-with? (str "/" (string/replace % class-file "$1")) ending)
                        (get class-files (source/file-name folders-and-name)))]
    (when (= 1 (count matches)) (first matches))))

(def resolvers
  {:clojure-namespace (fn [{:keys [units shared-namespaces]} path {:keys [specifier]}]
                        (when (contains? units specifier)
                          [{:unit (or (page-meant shared-namespaces path specifier) specifier)}]))
   :java-class (fn [index _path {:keys [specifier]}] (java-class-target index specifier))})
