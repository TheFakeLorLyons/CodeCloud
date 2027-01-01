(ns codecloud.languages.clojure.look
  "How Clojure files are known and colored."
  (:require [clojure.string :as string]))

(def ^:private clojure-special-names
  #{"def" "defn" "defn-" "defmacro" "defmulti" "defmethod" "defonce" "defprotocol"
    "defrecord" "deftype" "definterface" "defstruct" "deftest" "defspec"
    "let" "letfn" "fn" "fn*" "if" "if-let" "if-not" "if-some" "when" "when-let"
    "when-not" "when-some" "when-first" "cond" "condp" "case" "do" "loop" "recur"
    "try" "catch" "finally" "throw" "doseq" "dotimes" "for" "ns" "require" "import"
    "quote" "var" "new" "set!" "and" "or" "->" "->>" "as->" "cond->" "cond->>"
    "some->" "some->>" "binding" "with-open" "doto" "comment" "declare" "reify"
    "proxy" "extend-type" "extend-protocol" "in-ns"})

(defn- clojure-word-kind [word previous-significant _line _end]
  (let [[previous-kind previous-text] previous-significant]
    (cond
      (contains? #{"true" "false" "nil"} word) :constant
      (and (= :special previous-kind) (string/starts-with? previous-text "def")) :definition
      (and (= [:bracket "("] previous-significant)
           (or (contains? clojure-special-names word) (string/starts-with? word "def")))
      :special
      :else :text)))

(def ^:private clojure-lexicon
  {:spans [{:open "\"" :close "\"" :escape "\\" :kind :string}
           {:open "#\"" :close "\"" :escape "\\" :kind :string}]
   :patterns [[:space #"^[\s,]+"]
              [:comment #"^;.*"]
              [:constant #"^##(?:Inf|-Inf|NaN)"]
              [:discard #"^#_"]
              [:bracket #"^#[\{\(]"]
              [:reader #"^#(?:\?@|\?|'|=|:[^\s,\(\[\{]*)"]
              [:reader #"^#[a-zA-Z][^\s,\(\)\[\]\{\}\"]*"]
              [:bracket #"^[\(\)\[\]\{\}]"]
              [:string #"^\\(?:newline|space|tab|formfeed|backspace|return|u[0-9a-fA-F]{4}|o[0-7]{1,3}|.)"]
              [:reader #"^(?:~@|['`~@\^])"]
              ;; A name may hold a quote, as step', and not begin with one.
              [:keyword #"^::?[^\s,\(\)\[\]\{\}\";@\^`~\\]+"]
              [:number #"^[-+]?\d[^\s,\(\)\[\]\{\}\"';]*"]
              [:word #"^[^\s,\(\)\[\]\{\}\"';@\^`~\\][^\s,\(\)\[\]\{\}\";@\^`~\\]*"]]
   :word-kind clojure-word-kind
   :insignificant #{:space :comment}})

(def look
  {:id :clojure :label "Clojure" :tag "clj"
   :extensions #{"clj" "cljs" "cljc" "cljd" "cljr" "bb"}
   :shebangs #{"bb" "clojure" "clj"}
   :line-comment ";;"
   :project-markers ["deps.edn" "project.clj" "shadow-cljs.edn" "bb.edn" "build.boot"]
   :words {:unit ["namespace" "namespaces"] :uses "Requires" :used-by "Required by"}
   :cycles :error
   :analyzed? true
   :qualified-names? true
   :lisp? true
   :lexicon clojure-lexicon
   :accent {:day [0.50 0.15 145] :night [0.60 0.15 150]}
   :cycle-advice "Clojure refuses to load it. Removing any one require along the loop breaks it."
   :theme-scopes {:keyword ["constant.keyword"]
                  :special ["keyword.control" "storage.control"]
                  :definition ["entity.global"]
                  :reader []
                  :discard []}})
