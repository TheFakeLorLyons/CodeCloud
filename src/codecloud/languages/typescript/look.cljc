(ns codecloud.languages.typescript.look
  "How TypeScript files are known and colored."
  (:require [codecloud.languages.javascript.look :as javascript]
            [codecloud.languages.lexicons :refer [lexicon word-set]]))

(declare typescript-in-template)

(def ^:private typescript-lexicon
  (lexicon
   {:spans javascript/spans
    :regions [(javascript/template-string (fn [] typescript-in-template))]
    :patterns javascript/patterns
    :word-pattern javascript/word-pattern
    :words {:reserved (word-set (str javascript/reserved-words
                                     " interface type enum namespace declare abstract implements private"
                                     " protected public readonly keyof infer is satisfies asserts module"
                                     " override unique"))
            :constants (word-set "true false null undefined NaN Infinity this super")
            :defining #{"function" "class" "interface" "type" "enum" "namespace"}
            :types (word-set "string number boolean any unknown never void object symbol bigint")}}))

(def ^:private typescript-in-template
  (update typescript-lexicon :regions conj javascript/braced-code))

(def look
  {:id :typescript :label "TypeScript" :tag "ts"
   :extensions #{"ts" "mts" "cts" "tsx"}
   :shebangs #{"deno" "ts-node" "tsx"}
   :line-comment "//"
   :project-markers ["tsconfig.json"]
   :words {:unit ["module" "modules"] :uses "Imports" :used-by "Imported by"}
   :cycles :warning
   :analyzed? true
   :explicit-members? true
   :family :javascript
   :loading :javascript
   :lexicon typescript-lexicon
   :editor-ids #{"typescriptreact"}})
