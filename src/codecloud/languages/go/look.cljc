(ns codecloud.languages.go.look
  "How Go files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment single-quoted word-set]]))

(def ^:private go-lexicon
  (lexicon
   {:spans [block-comment line-comment
            {:open "`" :close "`" :kind :string}
            double-quoted single-quoted]
    :words {:reserved (word-set "break case chan const continue default defer else fallthrough for func go
                                 goto if import interface map package range return select struct switch
                                 type var")
            :constants (word-set "true false nil iota")
            :defining (word-set "func type")
            :types (word-set "bool byte complex64 complex128 error float32 float64 int int8 int16 int32
                              int64 rune string uint uint8 uint16 uint32 uint64 uintptr any")}}))

(def look
  {:id :go :label "Go" :tag "go"
   :extensions #{"go"}
   :line-comment "//"
   :project-markers ["go.mod"]
   :words {:unit ["file" "files"] :uses "Imports" :used-by "Imported by"}
   :cycles :error
   :lexicon go-lexicon})
