(ns codecloud.languages.html.resolve
  "Where the addresses of a page lead."
  (:require [clojure.string :as string]
            [codecloud.model.source :refer [ancestor-directories directory-of first-present joined]]))

(defn- page-target
  "An address from the root tries each folder above the page, nearest first."
  [{:keys [paths]} path specifier]
  (let [candidates (if (string/starts-with? specifier "/")
                     (map #(joined % specifier) (ancestor-directories path))
                     [(joined (directory-of path) specifier)])]
    (first-present paths (mapcat (fn [candidate]
                                   (when candidate
                                     [candidate (str candidate "/index.html") (str candidate ".html")]))
                                 candidates))))

(def resolvers
  {:html (fn [index path {:keys [specifier]}] (page-target index path specifier))})
