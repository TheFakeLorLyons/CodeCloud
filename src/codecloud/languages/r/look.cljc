(ns codecloud.languages.r.look
  "How R files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [brackets c-number multi-line-double-quoted multi-line-single-quoted
                     regex-quoted reserved-word-kind spacing word-set]]
            [codecloud.languages.r.names :as names]))

(def ^:private r-reserved-kind
  (reserved-word-kind {:reserved (word-set "if else repeat while function for in next break return switch
                                            library require")
                       :constants (word-set "TRUE FALSE NULL Inf NaN NA NA_integer_ NA_real_ NA_character_")
                       :defining #{}
                       :types #{}}))

(defn- r-word-kind
  "Assigning a function names it. After $ or @ any word is a member."
  [word [_previous-kind previous-text :as previous] line end]
  (cond
    (contains? #{"$" "@"} previous-text) :text
    (re-find #"^\s*(?:<<?-|=)\s*(?:function\b|\\\()" (subs line end)) :definition
    :else (r-reserved-kind word previous line end)))

(def ^:private r-raw-string
  "As r\"(...)\" or R'--[...]--'."
  {:open #"^[rR][\"']-*[\(\[\{]"
   :close-for (fn [opening]
                (let [last-index (dec (count opening))
                      closing-bracket (get {"(" ")" "[" "]" "{" "}"} (subs opening last-index))]
                  (re-pattern (str "^" (regex-quoted (str closing-bracket (subs opening 2 last-index) (subs opening 1 2)))))))
   :lexicon {:spans []
             :patterns [[:string #"^[^\)\]\}]+"] [:string #"^[\)\]\}]"]]
             :word-kind (fn [_word _previous _line _end] :string)
             :insignificant #{}}
   :open-kind :string
   :close-kind :string})

(def ^:private r-lexicon
  "Operators are read whole, so x<--1 assigns -1."
  {:spans [multi-line-double-quoted
           multi-line-single-quoted
           {:open "`" :close "`" :escape "\\" :kind :text}]
   :regions [r-raw-string]
   :patterns [spacing
              [:comment #"^#.*"]
              c-number
              brackets
              [:text #"^(?:<<-|->>|<-|->|<=|>=|==|!=|\|>|\|\||&&|:::|::|:=|\*\*|%[^%]*%)"]
              [:word #"^[A-Za-z.\u00AA-\uFFDC][A-Za-z0-9._\u00AA-\uFFDC]*"]]
   :word-kind r-word-kind
   :insignificant #{:space :comment}})

(def look
  {:id :r :label "R" :tag "r"
   :extensions #{"r"} :file-names #{".Rprofile"} :shebangs #{"Rscript"}
   :line-comment "#"
   :project-markers ["DESCRIPTION"]
   :words {:unit ["script" "scripts"] :uses "Uses" :used-by "Used by"}
   :sourced-share-names? true
   :names names/naming
   :analyzed? true
   :lexicon r-lexicon
   :accent {:day [0.36 0.07 235] :night [0.51 0.08 230]}})
