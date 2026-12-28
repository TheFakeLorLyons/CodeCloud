(ns codecloud.model.selection
  "Paths chosen by :include and :ignore patterns. An empty include takes
  everything."
  (:require [codecloud.model.ignore :as ignore]))

(defn compile-selection [{include-patterns :include ignore-patterns :ignore}]
  {:include-rules (when (seq include-patterns) [(ignore/rule-set "" include-patterns)])
   :ignore-rules (when (seq ignore-patterns) [(ignore/rule-set "" ignore-patterns)])})

(defn selected? [{:keys [include-rules ignore-rules]} path]
  (and (or (nil? include-rules) (ignore/ignored? include-rules path))
       (not (and ignore-rules (ignore/ignored? ignore-rules path)))))

(defn directory-pattern
  "Everything inside `path`. \"\" is the root."
  [path]
  (if (= "" path) "/**" (str "/" path "/")))

(defn file-pattern [path]
  (str "/" path))
