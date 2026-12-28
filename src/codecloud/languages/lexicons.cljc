(ns codecloud.languages.lexicons
  "Parts for building a language's lexicon. Reserved words are :special,
  defined names :definition, builtin types :keyword, and directives,
  decorators, and sigil variables :reader."
  (:require [clojure.string :as string]))

(defn word-set
  "From words parted by spaces or line ends."
  [text]
  (set (string/split (string/trim text) #"\s+")))

(def spacing [:space #"^\s+"])
(def brackets [:bracket #"^[\(\)\[\]\{\}]"])

(def c-number
  "As 0xFFu, 1.5e-3f, or 10_000n."
  [:number #"^(?:0[xX][0-9a-fA-F_]+|0[bB][01_]+|0[oO][0-7_]+|(?:\d[\d_]*(?:\.[\d_]*)?|\.\d[\d_]*)(?:[eEpP][+-]?\d+)?)[A-Za-z]*"])

(def block-comment {:open "/*" :close "*/" :kind :comment})
(def line-comment {:open "//" :close nil :kind :comment})
(def double-quoted {:open "\"" :close "\"" :escape "\\" :kind :string :single-line? true})
(def single-quoted {:open "'" :close "'" :escape "\\" :kind :string :single-line? true})
(def multi-line-double-quoted {:open "\"" :close "\"" :escape "\\" :kind :string})
(def multi-line-single-quoted {:open "'" :close "'" :escape "\\" :kind :string})

(defn reserved-word-kind
  "A word after a dot is :text, unless `reserved-after-dot?`."
  [{:keys [reserved constants defining types reserved-after-dot?]}]
  (fn [word previous _line _end]
    (let [[previous-kind previous-text] previous]
      (cond
        (and (= [:text "."] previous) (not reserved-after-dot?)) :text
        (contains? constants word) :constant
        (contains? reserved word) :special
        (and (= :special previous-kind) (contains? defining previous-text)) :definition
        (contains? types word) :keyword
        :else :text))))

(defn lexicon
  "`patterns` are tried before numbers, brackets, and words. `words` are
  {:reserved :constants :defining :types}."
  [{:keys [spans regions patterns words word-pattern]}]
  {:spans spans
   :regions (vec regions)
   :patterns (into (vec patterns)
                   [spacing c-number brackets [:word (or word-pattern #"^[A-Za-z_][A-Za-z0-9_]*")]])
   :word-kind (reserved-word-kind words)
   :insignificant #{:space :comment}})

(def ^:private words-before-expressions
  "A slash after one of these starts a regular expression."
  (word-set "return typeof instanceof in of new delete void throw case do else yield await"))

(defn- regex-may-open?
  "After < a slash closes a JSX tag."
  [previous]
  (let [[previous-kind previous-text] previous]
    (or (nil? previous)
        (and (= :bracket previous-kind) (contains? #{"(" "[" "{"} previous-text))
        (and (= :text previous-kind) (not (re-find #"^[A-Za-z0-9_$<]" previous-text)))
        (and (= :special previous-kind) (contains? words-before-expressions previous-text)))))

(def regex-literal
  {:open "/" :close "/" :escape "\\" :shelter ["[" "]"] :kind :string :single-line? true :allowed? regex-may-open?})

(defn regex-quoted
  "A regex for `text` as written."
  [text]
  (string/replace text #"[\\^$.|?*+()\[\]{}]" (fn [character] (str "\\" character))))

(def heredoc-body
  {:spans []
   :patterns [[:string #"^.+"]]
   :word-kind (fn [_word _previous _line _end] :string)
   :insignificant #{}})

(def plain
  "For text without a known syntax."
  {:spans []
   :patterns [spacing [:text #"^\S+"]]
   :word-kind (fn [_word _previous _line _end] :text)
   :insignificant #{:space}})
