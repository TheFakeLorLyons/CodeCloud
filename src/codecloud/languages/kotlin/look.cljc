(ns codecloud.languages.kotlin.look
  "How Kotlin files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment single-quoted word-set]]))

(def ^:private kotlin-lexicon
  (lexicon
   {:spans [block-comment line-comment
            {:open "\"\"\"" :close "\"\"\"" :kind :string}
            double-quoted single-quoted]
    :patterns [[:reader #"^@[A-Za-z_][\w.:]*"]]
    :words {:reserved (word-set "as break class continue do else for fun if in interface is object package
                                 return throw try typealias val var when while by catch constructor finally
                                 import init where abstract annotation companion const data enum external
                                 final infix inline inner internal lateinit open operator out override
                                 private protected public reified sealed suspend tailrec vararg")
            :constants (word-set "true false null this super")
            :defining (word-set "class interface object fun typealias")
            :types (word-set "Int Long Short Byte Double Float Boolean Char String Unit Any Nothing")}}))

(def look
  {:id :kotlin :label "Kotlin" :tag "kt"
   :extensions #{"kt" "kts"} :shebangs #{"kotlin"}
   :line-comment "//"
   :project-markers ["build.gradle.kts" "build.gradle"]
   :words {:unit ["file" "files"] :uses "Imports" :used-by "Imported by"}
   :lexicon kotlin-lexicon})
