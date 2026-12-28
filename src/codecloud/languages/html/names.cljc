(ns codecloud.languages.html.names
  "The classes, ids, and functions a page's attributes name, and the names
  in its scripts and styles."
  (:require [clojure.string :as string]
            [codecloud.languages.css.names :refer [style-names]]
            [codecloud.languages.token-names :refer [found-in whole]]))

(def ^:private id-attributes
  "Attributes that name elements by id."
  #{"id" "for" "form" "list" "headers" "aria-activedescendant" "aria-controls" "aria-describedby" "aria-details"
    "aria-errormessage" "aria-flowto" "aria-labelledby" "aria-owns" "popovertarget" "commandfor"})

(defn- attribute-of
  "In lower case, or nil."
  [[equals attribute]]
  (when (and (= "=" (:text equals)) (= :keyword (:kind attribute)))
    (string/lower-case (:text attribute))))

(defn- page-names
  [{:keys [kind text] :as token} [previous :as before] after]
  (let [attribute (when (= :string kind) (attribute-of before))
        words #"([^\s\"'=<>`]+)"
        member? (boolean (some->> (:text previous) (re-find #"(?:^|[^.])\.$")))]
    (cond
      (= "class" attribute) (found-in words "." token)
      (contains? id-attributes attribute) (found-in words "#" token)
      (= "href" attribute) (found-in #"^[\"']?(#[^\s\"']+)" "" token)
      (and attribute (string/starts-with? attribute "on")) (found-in #"([A-Za-z_$][\w$]*)\s*\(" "" token)
      attribute (found-in #"(?:^|[^\w-])(--[\w-]+)" "" token)
      (= :string kind) []
      member? []
      (and (contains? #{:text :definition} kind) (re-matches #"[A-Za-z_$][\w$]*" text)) (whole "" token)
      :else (style-names token before after))))

(defn- prose?
  "The nearest tag before it says whether it is in a script or a style sheet."
  [token-lines line index]
  (loop [line line
         index (dec index)]
    (cond
      (neg? line) true
      (neg? index) (recur (dec line) (dec (count (get token-lines (dec line)))))
      :else (let [[kind text] (get-in token-lines [line index])]
              (if (and (= :bracket kind) (contains? #{"<" "</"} text))
                (let [[_kind tag-name] (get-in token-lines [line (inc index)])]
                  (not (and (= "<" text) (contains? #{"script" "style"} (some-> tag-name string/lower-case)))))
                (recur line (dec index)))))))

(def naming
  {:in-token page-names
   ;; The words of a page name nothing.
   :silent? (fn [token-lines line {:keys [kind index]}] (and (not= :string kind) (prose? token-lines line index)))})
