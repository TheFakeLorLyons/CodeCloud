(ns codecloud.languages.java.look
  "How Java files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment reserved-word-kind single-quoted
                     word-set]]
            [codecloud.languages.java.names :as names]))

(def ^:private java-words
  {:reserved (word-set "abstract assert break case catch class const continue default do else enum
                        extends final finally for goto if implements import instanceof interface
                        native new package private protected public return static strictfp switch
                        synchronized throw throws transient try volatile while")
   :constants (word-set "true false null this super")
   :defining (word-set "class interface @interface enum record")
   :types (word-set "boolean byte char double float int long short void")})

(def ^:private contextual-words
  "Names anywhere but right before another word."
  (word-set "exports module open opens permits provides record requires sealed to transitive uses var when with yield"))

(def ^:private java-reserved-kind (reserved-word-kind java-words))

(defn- java-word-kind [word previous line end]
  (let [before-word? #(re-find #"^\s+(?!instanceof\b)[A-Za-z_$\u00AA-\uFFDC]" (subs line end))
        ;; What yields is any expression.
        before-value? #(re-find #"^\s+[\"'(\d!~-]" (subs line end))]
    (if (and (contains? contextual-words word)
             (not= [:text "."] previous)
             (or (before-word?) (and (= "yield" word) (before-value?))))
      :special
      (java-reserved-kind word previous line end))))

(def ^:private java-lexicon
  "Operators are read whole except >> and >>>, which may close type arguments."
  (assoc (lexicon
          {:spans [block-comment line-comment
                   {:open "\"\"\"" :close "\"\"\"" :escape "\\" :kind :string}
                   double-quoted single-quoted]
           :patterns [[:special #"^(?:@interface|non-sealed)\b"]
                      [:reader #"^@[A-Za-z_$][\w$]*(?:\.[A-Za-z_$][\w$]*)*"]
                      [:text #"^(?:::|->|\.\.\.|&&|\|\||\+\+|--|[-+*/%&|^=!<>]=)"]]
           :word-pattern #"^[A-Za-z_$\u00AA-\uFFDC][\w$\u00AA-\uFFDC]*"
           :words java-words})
         :word-kind java-word-kind))

(def look
  {:id :java :label "Java" :tag "java"
   :extensions #{"java"}
   :line-comment "//"
   :project-markers ["pom.xml" "build.gradle" "build.gradle.kts"]
   :names names/naming
   :analyzed? true
   :lexicon java-lexicon
   :accent {:day [0.71 0.29 328] :night [0.74 0.26 330]}
   :indent "    "})
