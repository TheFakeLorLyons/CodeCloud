(ns codecloud.languages.c.look
  "How C files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment single-quoted word-set]]))

(defn- after-include? [previous]
  (let [[previous-kind previous-text] previous]
    (and (= :reader previous-kind) (re-find #"^#\s*(?:include|import)" previous-text))))

(def reserved-words
  "auto break case const continue default do else enum extern for goto if inline register restrict
   return sizeof static struct switch typedef union volatile while _Alignas _Alignof _Atomic _Generic
   _Noreturn _Static_assert _Thread_local")

(def type-words
  "char double float int long short signed unsigned void bool _Bool _Complex size_t ssize_t ptrdiff_t
   int8_t int16_t int32_t int64_t uint8_t uint16_t uint32_t uint64_t intptr_t uintptr_t FILE")

(def ^:private number
  "C23 and C++14 group digits with apostrophes, which would otherwise open
  a character."
  [:number #"^(?:0[xX][0-9a-fA-F](?:'?[0-9a-fA-F])*|0[bB][01](?:'?[01])*|\d(?:'?\d)*(?:\.(?:\d(?:'?\d)*)?)?(?:[eEpP][+-]?\d+)?)[A-Za-z]*"])

(def patterns
  [[:reader #"^#\s*[A-Za-z_]+"]
   [:string #"^<[^<>\s]+>" after-include?]
   number])

(def ^:private c-lexicon
  (lexicon
   {:spans [block-comment line-comment double-quoted single-quoted]
    :patterns patterns
    :words {:reserved (word-set reserved-words)
            :constants (word-set "NULL true false")
            :defining (word-set "struct enum union")
            :types (word-set type-words)}}))

(def look
  {:id :c :label "C" :tag "c"
   :extensions #{"c" "h"}
   :line-comment "//"
   :project-markers ["CMakeLists.txt" "Makefile" "meson.build" "compile_commands.json"]
   :analyzed? true
   :grammar "tree-sitter-c.wasm"
   :lexicon c-lexicon
   :accent {:day [0.42 0.20 330] :night [0.58 0.20 330]}
   :theme-scopes {:keyword ["storage.type.built-in" "storage.type" "support.type"]}})
