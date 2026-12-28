(ns codecloud.languages.rust.look
  "How Rust files are known and colored."
  (:require [codecloud.languages.lexicons
             :refer [brackets line-comment multi-line-double-quoted reserved-word-kind spacing
                     word-set]]
            [codecloud.languages.rust.names :as names]))

(def ^:private rust-comment
  "One can hold others."
  {:spans []
   :regions [{:open #"^/\*" :close #"^\*/" :lexicon :self :open-kind :comment :close-kind :comment}]
   :patterns [[:comment #"^[^\n]+?(?=\*/|/\*|$)"]]
   :word-kind (fn [_word _previous _line _end] :comment)
   :insignificant #{}})

(def ^:private rust-raw-string
  "As br#\"a \"quoted\" word\"#."
  {:open #"^(?:br|cr|r)#*\""
   :close-for (fn [opening]
                (re-pattern (str "^\"" (apply str (filter #(= "#" (str %)) opening)))))
   :lexicon {:spans []
             :patterns [[:string #"^[^\"]+"] [:string #"^\""]]
             :word-kind (fn [_word _previous _line _end] :string)
             :insignificant #{}}
   :open-kind :string
   :close-kind :string})

(def ^:private rust-reserved-kind
  (reserved-word-kind {:reserved (word-set "as async await break const continue crate dyn else enum extern fn for if
                                            impl in let loop match mod move mut pub ref return static struct super
                                            trait type unsafe use where while")
                       :constants (word-set "true false self Self")
                       :defining (word-set "fn struct enum trait mod type union macro_rules!")
                       :types (word-set "i8 i16 i32 i64 i128 isize u8 u16 u32 u64 u128 usize f32 f64 bool char str")}))

(defn- rust-word-kind
  "The await of maze.await is reserved, as nothing else after a dot is."
  [word previous line end]
  (if (= "await" word) :special (rust-reserved-kind word previous line end)))

(def ^:private rust-lexicon
  "Operators are read whole except >> and <<, which may close or open type
  arguments. union and the like are reserved only where an item begins."
  {:spans [line-comment multi-line-double-quoted]
   :regions [(assoc (first (:regions rust-comment)) :open #"^/\*(?:\*(?!/)|!)?" :lexicon rust-comment)
             rust-raw-string]
   :patterns [spacing
              [:comment #"^#!(?!\s*\[).*"]
              [:string #"^b?'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F_]+\}|.)|[^\\']|[\uD800-\uDBFF][\uDC00-\uDFFF])'"]
              [:string #"^[bc](?=\")"]
              [:reader #"^'[A-Za-z_]\w*"]
              [:reader #"^#!?(?=\s*\[)"]
              [:special #"^macro_rules!"]
              [:reader #"^[A-Za-z_]\w*!(?=\s*[\(\[\{])"]
              [:special #"^union(?=\s+[A-Za-z_]\w*\s*(?:<|\{|where\b|$))"]
              [:special #"^(?:default|safe)(?=\s+(?:async|const|unsafe|extern|fn|type|impl|static)\b)"]
              [:special #"^auto(?=\s+trait\b)"]
              [:special #"^raw(?=\s+(?:const|mut)\b)"]
              [:number #"^(?:0[xob][0-9a-fA-F_]+\w*|\d[\d_]*(?:\.\d[\d_]*|\.(?![._A-Za-z]))?(?:[eE][+-]?[\d_]+)?(?:[A-Za-z_]\w*)?)"]
              [:text #"^(?:::|->|=>|\.\.=|\.\.\.|\.\.|&&|\|\||[-+*/%^&|=!<>]=|\.)"]
              brackets
              [:word #"^(?:r#)?[A-Za-z_\u00AA-\uFFDC][\w\u00AA-\uFFDC]*"]]
   :word-kind rust-word-kind
   :insignificant #{:space :comment}})

(def look
  {:id :rust :label "Rust" :tag "rs"
   :extensions #{"rs"}
   :line-comment "//"
   :project-markers ["Cargo.toml"]
   :words {:unit ["module" "modules"] :uses "Uses" :used-by "Used by"}
   :names names/naming
   :analyzed? true
   :lexicon rust-lexicon
   :accent {:day [0.38 0.09 55] :night [0.52 0.12 55]}
   :indent "    "})
