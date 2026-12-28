(ns codecloud.languages.clojure.resolve
  "Where namespaces and classes lead."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private class-file #"([^/]+)\.(?:java|kt)$")

(defn index
  "Class files by their own names, since a project may import many classes."
  [{:keys [paths]}]
  {:class-files (group-by #(second (re-find class-file %)) (filter #(re-find class-file %) paths))})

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
  {:clojure-namespace (fn [{:keys [units]} _path {:keys [specifier]}]
                        (when (contains? units specifier) [{:unit specifier}]))
   :java-class (fn [index _path {:keys [specifier]}] (java-class-target index specifier))})
