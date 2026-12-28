(ns codecloud.languages.html.look
  "How HTML files are known and colored."
  (:require [clojure.string :as string]
            [codecloud.languages.css.look :as css]
            [codecloud.languages.html.names :as names]
            [codecloud.languages.javascript.look :as javascript]
            [codecloud.languages.lexicons :refer [spacing]]))

(defn- any-case
  "A regex fragment that works on the JVM and in JavaScript."
  [word]
  (apply str (map (fn [character]
                    (let [letter (str character)]
                      (if (= (string/lower-case letter) (string/upper-case letter))
                        letter
                        (str "[" (string/lower-case letter) (string/upper-case letter) "]"))))
                  word)))

(def ^:private html-tag
  {:spans [{:open "\"" :close "\"" :kind :string}
           {:open "'" :close "'" :kind :string}]
   :patterns [spacing
              [:text #"^="]
              [:word #"^[^\s=/>\"']+"]]
   :word-kind (fn [_word previous _line _end]
                (cond
                  (nil? previous) :special
                  (= [:text "="] previous) :string
                  :else :keyword))
   :insignificant #{:space}})

(defn- embedded-region
  "The script after <script> or the style sheet after <style>."
  [opening tag-name]
  (when (= "<" opening)
    (case (string/lower-case (or tag-name ""))
      "script" {:lexicon (:lexicon javascript/look) :close (re-pattern (str "^</" (any-case "script"))) :close-before? true}
      "style" {:lexicon (:lexicon css/look) :close (re-pattern (str "^</" (any-case "style"))) :close-before? true}
      nil)))

(def ^:private html-lexicon
  {:spans [{:open "<!--" :close "-->" :kind :comment}
           {:open "<!" :close ">" :kind :reader}
           {:open "<?" :close "?>" :kind :reader}]
   :regions [{:open #"^</?(?=[A-Za-z])"
              :close #"^/?>"
              :lexicon html-tag
              :open-kind :bracket
              :close-kind :bracket
              :then embedded-region}]
   :patterns [spacing
              [:constant #"^&(?:#\d+|#[xX][0-9a-fA-F]+|[A-Za-z]\w*);"]
              [:text #"^[^\s<&]+"]]
   :word-kind (fn [_word _previous _line _end] :text)
   :insignificant #{:space :comment}})

(def look
  {:id :html :label "HTML" :tag "html"
   :extensions #{"html" "htm" "xhtml"}
   :words {:unit ["page" "pages"] :uses "Loads" :used-by "Loaded by"}
   :names names/naming
   :analyzed? true
   :lexicon html-lexicon
   :accent {:day [0.68 0.16 55] :night [0.80 0.14 52]}})
