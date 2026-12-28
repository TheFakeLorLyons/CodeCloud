(ns codecloud.languages.php.look
  "How PHP files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment heredoc-body lexicon line-comment multi-line-double-quoted
                     multi-line-single-quoted word-set]]))

(def ^:private php-lexicon
  (lexicon
   {:spans [block-comment line-comment multi-line-double-quoted multi-line-single-quoted]
    :regions [{:open #"^<<<\s*(['\"]?)([A-Za-z_][A-Za-z0-9_]*)\1"
               :close-for (fn [found] (re-pattern (str "^\\s*" (nth found 2) "\\b")))
               :next-line? true
               :lexicon heredoc-body
               :open-kind :reader
               :close-kind :reader}]
    :patterns [[:reader #"^<\?(?:php|=)?"]
               [:reader #"^\?>"]
               [:comment #"^#(?!\[).*"]
               [:reader #"^\$[A-Za-z_]\w*"]
               [:reader #"^#\["]]
    :words {:reserved (word-set "abstract and array as break callable case catch class clone const continue
                                 declare default do echo else elseif empty enum extends final finally fn for
                                 foreach function global goto if implements include include_once instanceof
                                 insteadof interface isset list match namespace new or print private
                                 protected public readonly require require_once return static switch throw
                                 trait try unset use var while xor yield")
            :constants (word-set "true false null TRUE FALSE NULL")
            :defining (word-set "function class interface trait enum")
            :types (word-set "int float bool string void mixed never object iterable")}}))

(def look
  {:id :php :label "PHP" :tag "php"
   :extensions #{"php"} :shebangs #{"php"}
   :line-comment "//"
   :project-markers ["composer.json"]
   :words {:unit ["file" "files"] :uses "Includes" :used-by "Included by"}
   :lexicon php-lexicon})
