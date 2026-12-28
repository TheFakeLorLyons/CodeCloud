(ns codecloud.languages.css.resolve
  "Where style sheet imports lead."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source :refer [directory-of first-present joined]]))

(defn- style-sheet-target
  "Tries the partials and index files Sass looks for."
  [{:keys [paths]} path specifier]
  (when-not (re-find #"^(?:[A-Za-z][A-Za-z0-9+.-]*:|//|~)" specifier)
    (let [candidate (if (string/starts-with? specifier "/")
                      (joined "" specifier)
                      (joined (directory-of path) specifier))]
      (when candidate
        (let [folder (directory-of candidate)
              stem (source/file-name candidate)
              in-folder (fn [file-name] (joined folder file-name))]
          (first-present paths
                         (concat [candidate]
                                 (for [prefix ["" "_"]
                                       extension [".scss" ".sass" ".css" ".less"]]
                                   (in-folder (str prefix stem extension)))
                                 [(str candidate "/_index.scss") (str candidate "/index.scss")
                                  (str candidate "/_index.sass")])))))))

(def resolvers
  {:css (fn [index path {:keys [specifier]}] (style-sheet-target index path specifier))})
