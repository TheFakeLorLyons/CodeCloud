(ns codecloud.languages.clojure
  "Clojure's adapter. codecloud.model.parse reads a namespace's forms, and
  this adds the imports that reach other languages, such as the
  JavaScript modules a ClojureScript namespace requires, the Java classes
  it imports, which no other adapter reads, and the scripts its shell
  calls run."
  (:require [codecloud.languages.shell :as shell]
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
