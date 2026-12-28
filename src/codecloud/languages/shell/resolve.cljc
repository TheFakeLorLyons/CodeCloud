(ns codecloud.languages.shell.resolve
  "Where the paths that commands name lead."
  (:require [codecloud.model.source :refer [directory-of first-present joined]]))

(defn- command-path-target [{:keys [paths]} path specifier]
  (let [[_ after-variable] (re-find #"^(?:\$\{?[A-Za-z_][A-Za-z0-9_]*\}?|\$\(.*?\))/(.*)$" specifier)]
    (cond
      after-variable (first-present paths [(joined (directory-of path) after-variable)])
      (re-find #"^[$~/]" specifier) nil
      :else (first-present paths [(joined (directory-of path) specifier) (joined "" specifier)]))))

(def resolvers
  {:path (fn [index path {:keys [specifier]}] (command-path-target index path specifier))})
