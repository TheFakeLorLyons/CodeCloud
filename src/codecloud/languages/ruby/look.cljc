(ns codecloud.languages.ruby.look
  "How Ruby files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [lexicon multi-line-double-quoted multi-line-single-quoted regex-literal
                     word-set]]))

(def ^:private ruby-lexicon
  (lexicon
   {:spans [multi-line-double-quoted
            multi-line-single-quoted
            regex-literal]
    :patterns [[:comment #"^#.*"]
               [:keyword #"^:[A-Za-z_]\w*[?!]?"]
               [:reader #"^@@?[A-Za-z_]\w*"]
               [:reader #"^\$[A-Za-z_]\w*"]]
    :word-pattern #"^[A-Za-z_]\w*[?!]?"
    :words {:reserved (word-set "alias and begin BEGIN break case class def defined? do else elsif end END
                                 ensure for if in module next not or redo rescue retry return super then
                                 undef unless until when while yield require require_relative include
                                 extend raise lambda proc attr_accessor attr_reader attr_writer private
                                 protected public")
            :constants (word-set "true false nil self __FILE__ __LINE__")
            :defining (word-set "def class module")
            :types #{}}}))

(def look
  {:id :ruby :label "Ruby" :tag "rb"
   :extensions #{"rb" "rake" "gemspec"} :file-names #{"Rakefile" "Gemfile"} :shebangs #{"ruby"}
   :line-comment "#"
   :project-markers ["Gemfile"]
   :words {:unit ["file" "files"] :uses "Requires" :used-by "Required by"}
   :cycles :warning
   :lexicon ruby-lexicon})
