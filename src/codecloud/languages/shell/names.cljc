(ns codecloud.languages.shell.names
  "The variables and commands a script names."
  (:require [clojure.string :as string]
            [codecloud.languages.token-names :refer [found-in whole]]))

(def ^:private shell-assignment #"^([A-Za-z_][A-Za-z0-9_]*)\+?=")

(defn- shell-names
  [{:keys [kind text] :as token} _before _after]
  (cond
    (and (= :reader kind) (string/starts-with? text "$")) (found-in #"\$\{?[#!]?([A-Za-z_][A-Za-z0-9_]*)" "" token)
    (not (contains? #{:text :definition} kind)) []
    (re-find shell-assignment text) (map #(assoc % :assigned? true) (take 1 (found-in shell-assignment "" token)))
    (re-matches #"[A-Za-z_][\w.:-]*" text) (whole "" token)
    :else []))

(def naming {:in-token shell-names})
