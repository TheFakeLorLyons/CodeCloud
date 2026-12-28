(ns codecloud.languages.python.look
  "How Python files are known and colored."
  (:require [codecloud.languages.lexicons :refer [double-quoted lexicon single-quoted word-set]]))

(def ^:private python-lexicon
  (lexicon
   {:spans [{:open "\"\"\"" :close "\"\"\"" :escape "\\" :kind :string}
            {:open "'''" :close "'''" :escape "\\" :kind :string}
            double-quoted
            single-quoted]
    :patterns [[:comment #"^#.*"]
               [:string #"^(?:[rR][bBfF]?|[bBfF][rR]?|[uU])(?=[\"'])"]
               [:reader #"^@[A-Za-z_][\w.]*"]
               [:number #"^(?:0[xX][0-9a-fA-F_]+|0[oO][0-7_]+|0[bB][01_]+|(?:\d[\d_]*(?:\.[\d_]*)?|\.\d[\d_]*)(?:[eE][+-]?\d+)?[jJ]?)"]]
    :words {:reserved (word-set "and as assert async await break class continue def del elif else except
                                 finally for from global if import in is lambda nonlocal not or pass raise
                                 return try while with yield")
            :constants (word-set "True False None")
            :defining #{"def" "class"}
            :types #{}
            :reserved-after-dot? true}}))

(def look
  {:id :python :label "Python" :tag "py"
   :extensions #{"py" "pyi" "pyw"}
   :shebangs #{"python" "pypy"}
   :line-comment "#"
   :project-markers ["pyproject.toml" "setup.py" "setup.cfg"]
   :words {:unit ["module" "modules"] :uses "Imports" :used-by "Imported by"}
   :cycles :warning
   :analyzed? true
   :explicit-members? true
   :lexicon python-lexicon
   :accent {:day [0.50 0.16 258] :night [0.66 0.15 258]}
   :cycle-advice (str "Python allows it, but a module using another's names mid-load fails. Moving one import into "
                      "the function that needs it breaks the loop.")
   :indent "    "
   :opens-block #":$"})
