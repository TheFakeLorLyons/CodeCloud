(ns codecloud.presentation.wording
  "Words for a cloud's pages in its own languages."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.page :as page]))

(defn- languages-present
  "Leaves out file types."
  [snapshot]
  (into (sorted-set) (comp (map page/language-of) (remove catalog/file-type?)) (vals (:namespaces snapshot))))

(defn unit-words
  "[singular plural], module for a mix."
  [snapshot]
  (let [present (languages-present snapshot)]
    (cond
      (= 1 (count present)) (:unit (:words (catalog/language (first present))))
      (and (empty? present) (seq (:namespaces snapshot))) ["file" "files"]
      :else ["module" "modules"])))

(defn node-words [node]
  (:words (catalog/language (page/language-of node))))

(defn kind-description
  "Such as Python module. nil for a Clojure namespace that has its name."
  [node]
  (case (:kind node)
    :namespace (when (page/named-by-path? node) (str "Declares " (:namespace node) ", as another page does"))
    :script "Script without a namespace"
    :module (let [{:keys [label words]} (catalog/language (page/language-of node))]
              (str label " " (first (:unit words))))
    nil))

(defn cycle-heading [severity]
  (if (= :warning severity) "↻ Cyclic import" "↻ Cyclic dependency"))

(defn cycle-explanation [{:keys [severity platforms]}]
  (let [platform (first (sort platforms))
        {:keys [label cycles cycle-advice]} (catalog/language (if (contains? catalog/clojure-platforms platform) :clojure platform))]
    (cond
      (and cycle-advice (= severity cycles)) cycle-advice
      (= :warning severity) "Allowed by the language, with care."
      :else (str label " refuses to build it. Removing any one import along the loop breaks it."))))
