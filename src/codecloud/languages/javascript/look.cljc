(ns codecloud.languages.javascript.look
  "How JavaScript files are known and colored."
  (:require [clojure.string :as string]
            [codecloud.languages.lexicons
             :refer [block-comment double-quoted lexicon line-comment regex-literal
                     single-quoted word-set]]))

;; The words between JSX tags are lexed as code. A span that opens there would
;; swallow the brackets after it and hide every definition below, so these
;; stay shut where only such words can be.

(defn- quote-may-open?
  "Not right after a name, as in Don't between JSX tags."
  [[previous-kind] line position]
  (or (zero? position)
      (= :special previous-kind)
      (not (re-find #"(?u)[\p{L}\p{N}_$)\]}]" (subs line (dec position) position)))))

(defn- outside-address?
  "Not a slash of https://example.com."
  [_previous line position]
  (not (re-find #"\b(?:https?|ftp|file|wss?):/?$" (subs line 0 position))))

(defn- regex-fits?
  "Not after a tag, as in <b>1</b> / 2."
  [[_previous-kind previous-text :as previous] line position]
  (and (outside-address? previous line position)
       (or (not= ">" previous-text)
           (some? (re-find #"(?:^|=>)\s*$" (subs line 0 position))))))

(defn- template-fits?
  "Not a backtick among the words between JSX tags."
  [[previous-kind previous-text] line position]
  (let [before (subs line 0 position)
        after-name? (and (contains? #{:text :constant :number} previous-kind)
                         (re-find #"[A-Za-z0-9_$]$" previous-text)
                         (re-find #"(?:^|\s)$" before))
        after-tag? (and (= ">" previous-text)
                        (re-find #"(?:^|[^A-Za-z0-9_$.])</?[A-Za-z][^<>]*>\s*$" before)
                        (not (string/includes? (subs line (inc position)) "`")))]
    (not (or after-name? after-tag?))))

(defn template-string
  "`code-lexicon` gives the lexicon of the code in ${...}."
  [code-lexicon]
  {:open #"^`" :open-kind :string :close #"^`" :close-kind :string :fits? template-fits?
   :lexicon {:regions [{:open #"^\$\{" :open-kind :reader :close #"^\}" :close-kind :reader :lexicon code-lexicon}]
             :patterns [[:string #"^[^`\\$]*(?:(?:\\(?:.|$)|\$(?!\{))[^`\\$]*)*"]]}})

(def braced-code
  "Tells a brace in a template's code from the one that ends it."
  {:open #"^\{" :open-kind :bracket :close #"^\}" :close-kind :bracket :lexicon :self})

(def spans
  [block-comment
   (assoc line-comment :fits? outside-address?)
   (assoc regex-literal :fits? regex-fits? :must-close? true)
   (assoc double-quoted :fits? quote-may-open?)
   (assoc single-quoted :fits? quote-may-open?)])

(def patterns
  [[:comment #"^#!.*"]
   [:reader #"^@[A-Za-z_$][\w$.]*"]
   [:text #"^#[A-Za-z_$][\w$]*"]])

(def reserved-words
  "break case catch class const continue debugger default delete do else export extends finally for
   function if import in instanceof let new return switch throw try typeof var void while with yield
   async await of from as static")

(def word-pattern #"^[A-Za-z_$][A-Za-z0-9_$]*")

(declare javascript-in-template)

(def ^:private javascript-lexicon
  (lexicon
   {:spans spans
    :regions [(template-string (fn [] javascript-in-template))]
    :patterns patterns
    :word-pattern word-pattern
    :words {:reserved (word-set reserved-words)
            :constants (word-set "true false null undefined NaN Infinity this super")
            :defining #{"function" "class"}
            :types #{}}}))

(def ^:private javascript-in-template
  (update javascript-lexicon :regions conj braced-code))

(def look
  {:id :javascript :label "JavaScript" :tag "js"
   :extensions #{"js" "mjs" "cjs" "jsx"}
   :shebangs #{"node"}
   :line-comment "//"
   :project-markers ["package.json"]
   :words {:unit ["module" "modules"] :uses "Imports" :used-by "Imported by"}
   :cycles :warning
   :analyzed? true
   :explicit-members? true
   :lexicon javascript-lexicon
   :accent {:day [0.80 0.15 98] :night [0.92 0.14 100]}
   :cycle-advice (str "JavaScript allows it, but a value read before its module loads is undefined. Moving the shared "
                      "part into its own module breaks the loop.")
   :editor-ids #{"javascriptreact"}})
