(ns codecloud.languages.css.look
  "How CSS, SCSS, Sass, and Less files are known and colored."
  (:require [codecloud.languages.css.names :as names]
            [codecloud.languages.lexicons :refer [block-comment double-quoted single-quoted spacing]]))

(defn- css-line-comment-may-open?
  "The // of http://example.com is no comment."
  [previous]
  (or (nil? previous) (contains? #{[:bracket "{"] [:bracket "}"] [:text ";"]} previous)))

(def ^:private css-spans
  [block-comment
   {:open "//" :close nil :kind :comment :allowed? css-line-comment-may-open?}
   double-quoted
   single-quoted])

(defn- selector-may-start?
  "Not right after a word, as in math.div."
  [previous]
  (let [[previous-kind previous-text] previous]
    (not (and (= :text previous-kind) (re-find #"^[\w-]" previous-text)))))

(def ^:private css-patterns
  [spacing
   [:constant #"^#[0-9a-fA-F]{3,8}(?![\w-])"]
   [:definition #"^[.#][A-Za-z_-][\w-]*" selector-may-start?]
   [:special #"^@[A-Za-z_-][\w-]*"]
   [:reader #"^\$[A-Za-z_-][\w-]*"]
   [:reader #"^!\s*[A-Za-z]+"]
   [:reader #"^&"]
   [:bracket #"^[()\[\]]"]
   [:number #"^-?(?:\d+\.?\d*|\.\d+)(?:%|[A-Za-z]+)?"]])

(defn- css-declaration-word-kind
  "A word before a colon is a property, unless a brace follows on the line,
  as in a:hover."
  [word previous line end]
  (let [rest-of-line (subs line end)
        declaration-start? (or (nil? previous) (contains? #{[:bracket "{"] [:bracket "}"] [:text ";"]} previous))]
    (cond
      (and declaration-start? (re-find #"^\s*:[^;{]*\{" rest-of-line)) :definition
      (and declaration-start? (re-find #"^\s*:(?!:)" rest-of-line)) :keyword
      (and declaration-start? (re-find #"^[^;:]*\{" rest-of-line)) :definition
      :else (if (contains? #{"inherit" "initial" "unset" "none" "auto"} word) :constant :text))))

(def ^:private css-block-region
  {:open #"^\{" :close #"^\}" :open-kind :bracket :close-kind :bracket})

(def ^:private css-block
  {:spans css-spans
   :regions [(assoc css-block-region :lexicon :self)]
   :patterns (conj css-patterns [:word #"^[A-Za-z_-][\w-]*"])
   :word-kind css-declaration-word-kind
   :insignificant #{:space :comment}})

(def ^:private css-lexicon
  {:spans css-spans
   :regions [(assoc css-block-region :lexicon css-block)]
   :patterns (conj css-patterns [:word #"^[A-Za-z_*-][\w-]*"])
   :word-kind (fn [word _previous _line _end]
                (if (contains? #{"and" "or" "not" "only" "from" "to"} word) :special :definition))
   :insignificant #{:space :comment}})

(def look
  {:id :css :label "CSS" :tag "css"
   :extensions #{"css" "scss" "sass" "less"}
   :line-comment "//"
   :words {:unit ["style sheet" "style sheets"] :uses "Imports" :used-by "Imported by"}
   :names names/naming
   :analyzed? true
   :lexicon css-lexicon
   :accent {:day [0.65 0.15 305] :night [0.82 0.13 305]}
   :theme-scopes {:keyword ["support.type.property-name" "support.type"]}})
