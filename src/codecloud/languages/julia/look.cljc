(ns codecloud.languages.julia.look
  "How Julia files are known and colored."
  (:require [codecloud.languages.lexicons :refer [lexicon multi-line-double-quoted word-set]]))

(def ^:private julia-lexicon
  (lexicon
   {:spans [{:open "#=" :close "=#" :kind :comment}
            {:open "\"\"\"" :close "\"\"\"" :escape "\\" :kind :string}
            multi-line-double-quoted]
    :patterns [[:comment #"^#.*"]
               [:string #"^'(?:\\.|[^\\'])'"]
               [:keyword #"^:[A-Za-z_]\w*"]
               [:reader #"^@[A-Za-z_][\w.]*"]]
    :word-pattern #"^[A-Za-z_]\w*!?"
    :words {:reserved (word-set "abstract baremodule begin break catch const continue do else elseif end
                                 export finally for function global if import in isa let local macro module
                                 mutable primitive quote return struct try type using where while")
            :constants (word-set "true false nothing missing")
            :defining (word-set "function struct module macro")
            :types #{}}}))

(def look
  {:id :julia :label "Julia" :tag "jl"
   :extensions #{"jl"} :shebangs #{"julia"}
   :line-comment "#"
   :project-markers ["Project.toml"]
   :words {:unit ["file" "files"] :uses "Includes" :used-by "Included by"}
   :lexicon julia-lexicon})
