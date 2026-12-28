(ns codecloud.languages.csharp.look
  "How C# files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment single-quoted word-set]]))

(def ^:private csharp-lexicon
  (lexicon
   {:spans [block-comment line-comment
            {:open "@\"" :close "\"" :kind :string}
            double-quoted single-quoted]
    :patterns [[:reader #"^#\s*[A-Za-z]+"]]
    :words {:reserved (word-set "abstract as base break case catch checked class const continue default
                                 delegate do else enum event explicit extern finally fixed for foreach goto
                                 if implicit in interface internal is lock namespace new operator out
                                 override params private protected public readonly ref return sealed
                                 sizeof stackalloc static struct switch throw try typeof unchecked unsafe
                                 using virtual volatile while async await record yield partial where")
            :constants (word-set "true false null this")
            :defining (word-set "class interface enum struct record namespace")
            :types (word-set "bool byte char decimal double float int long object sbyte short string uint
                              ulong ushort void var dynamic")}}))

(def look
  {:id :csharp :label "C#" :tag "c#"
   :extensions #{"cs"}
   :line-comment "//"
   :lexicon csharp-lexicon
   :accent {:day [0.58 0.10 210] :night [0.70 0.11 200]}})
