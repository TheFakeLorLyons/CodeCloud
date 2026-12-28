(ns codecloud.languages.scopes
  "Token kinds for TextMate scopes, so a page VS Code's grammar colors
  matches a lexed one."
  (:require [clojure.string :as string]))

(def ^:private scope-kinds
  "The longest prefix wins. keyword.operator stays plain, as in most themes."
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
  "The innermost known scope decides. `scope-names` are outermost first."
  [scope-names]
  (some scope-kind (reverse scope-names)))
