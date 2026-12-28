(ns codecloud.languages.lua.look
  "How Lua files are known and colored."
  (:require [codecloud.languages.lexicons :refer [double-quoted lexicon single-quoted word-set]]))

(def ^:private lua-lexicon
  (lexicon
   {:spans [{:open "--[[" :close "]]" :kind :comment}
            {:open "--" :close nil :kind :comment}
            {:open "[[" :close "]]" :kind :string}
            double-quoted
            single-quoted]
    :words {:reserved (word-set "and break do else elseif end for function goto if in local not or repeat
                                 return then until while")
            :constants (word-set "true false nil self")
            :defining #{"function"}
            :types #{}}}))

(def look
  {:id :lua :label "Lua" :tag "lua"
   :extensions #{"lua"} :shebangs #{"lua" "luajit"}
   :line-comment "--"
   :words {:unit ["module" "modules"] :uses "Requires" :used-by "Required by"}
   :cycles :warning
   :lexicon lua-lexicon})
