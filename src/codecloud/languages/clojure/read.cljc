(ns codecloud.languages.clojure.read
  "Reads Clojure through codecloud.model.parse, and adds the JavaScript
  modules, Java classes, and scripts a namespace reaches."
  (:require [codecloud.languages.clojure.link :as link]
            [codecloud.languages.clojure.resolve :as resolve]
            [codecloud.languages.shell.read :as shell]
            [codecloud.model.parse :as parse]))

(defn- interop-imports
  [{:keys [requirements class-imports commands]}]
  (into []
        (concat
         (for [{:keys [target js-module?]} requirements
               :when js-module?]
           {:specifier target :kind :interop :resolver :javascript :binds [] :replaces-requirement target
            :drop-unresolved? true})
         (for [class-name class-imports]
           {:specifier class-name :kind :interop :resolver :java-class :binds [] :drop-unresolved? true})
         (for [{:keys [text line]} commands
               found (shell/command-imports text line)]
           (assoc found :drop-unresolved? true)))))

(defn read-namespace [path text options]
  (let [facts (parse/analyze-file path text options)]
    (assoc facts
           :language :clojure
           :unit-id (or (:namespace facts) path)
           :imports (interop-imports facts))))

(def adapter {:read read-namespace :link link/with-pages :index resolve/index :resolvers resolve/resolvers})
