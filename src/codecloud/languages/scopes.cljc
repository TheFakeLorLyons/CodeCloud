(ns codecloud.languages.scopes
  "The cloud's token kinds for the scopes TextMate grammars give text, so a
  page colored by VS Code's grammar matches a lexed one. The innermost scope
  with a known prefix decides, and the longest prefix wins."
  (:require [clojure.string :as string]))

(def ^:private scope-kinds
  "Scope prefixes, as grammars name text, and the kind each gives. Text
  under keyword.operator stays plain, as themes keep operators."
  {"comment" :comment
   "punctuation.definition.comment" :comment
   "string" :string
   "punctuation.definition.string" :string
   "markup.inline.raw" :string
   "constant.numeric" :number
   "constant.language" :constant
   "constant.character" :constant
   "constant.other" :constant
   "support.constant" :constant
   "variable.language" :constant
   "keyword" :special
   "keyword.operator" :text
   "storage" :special
   "storage.type" :keyword
   "support.type" :keyword
   "support.class" :keyword
   "support.function" :keyword
   "entity.other.attribute-name" :keyword
   "entity.name" :definition
   "entity.name.tag" :special
   "markup.heading" :definition
   "meta.preprocessor" :reader
   "keyword.control.directive" :reader})

(defn- names? [prefix scope]
  (or (= prefix scope) (string/starts-with? scope (str prefix "."))))

(def ^:private scope-kind
  (memoize
   (fn [scope]
     (some->> (keys scope-kinds)
              (filter #(names? % scope))
              seq
              (apply max-key count)
              (get scope-kinds)))))

(defn kind-of
  "The kind of text whose scopes, outermost first, are `scope-names`, or
  nil when no prefix names any of them."
  [scope-names]
  (some scope-kind (reverse scope-names)))
