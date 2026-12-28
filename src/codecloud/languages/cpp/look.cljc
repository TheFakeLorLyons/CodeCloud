(ns codecloud.languages.cpp.look
  "How C++ files are known and colored."
  (:require [codecloud.languages.c.look :as c]
            [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment regex-quoted single-quoted
                     word-set]]))

(def ^:private raw-string-body
  "Stops at each closing parenthesis, for the region to test the delimiter."
  {:spans []
   :patterns [[:string #"^[^)]+"] [:string #"^\)"]]
   :word-kind (fn [_word _previous _line _end] :string)
   :insignificant #{}})

(def ^:private raw-string
  "As R\"sql(...)sql\", over several lines too."
  {:open #"^(?:u8|u|U|L)?R\"([^()\\\s\"]{0,16})\("
   :close-for (fn [found] (re-pattern (str "^\\)" (regex-quoted (second found)) "\"")))
   :lexicon raw-string-body
   :open-kind :string
   :close-kind :string})

(def ^:private cpp-lexicon
  (lexicon
   {:spans [block-comment line-comment double-quoted single-quoted]
    :regions [raw-string]
    :patterns c/patterns
    :words {:reserved (word-set (str c/reserved-words
                                     " alignas alignof asm catch class concept consteval constexpr constinit"
                                     " const_cast co_await co_return co_yield decltype delete dynamic_cast"
                                     " explicit export final friend mutable namespace new noexcept operator"
                                     " override private protected public reinterpret_cast requires"
                                     " static_assert static_cast template thread_local throw try typeid"
                                     " typename using virtual and or not xor import module"))
            :constants (word-set "nullptr NULL true false this")
            :defining (word-set "struct enum union class namespace concept")
            :types (word-set (str c/type-words " wchar_t char8_t char16_t char32_t auto"))}}))

(def look
  {:id :cpp :label "C++" :tag "c++"
   :extensions #{"cc" "cpp" "cxx" "c++" "hpp" "hh" "hxx" "h++" "inl" "ipp" "tpp" "cppm" "ixx" "mpp" "cxxm" "ccm" "c++m"}
   :line-comment "//"
   :project-markers ["CMakeLists.txt" "meson.build" "compile_commands.json"]
   :analyzed? true
   :grammar "tree-sitter-cpp.wasm"
   :family :c
   :loading :c
   :lexicon cpp-lexicon})
