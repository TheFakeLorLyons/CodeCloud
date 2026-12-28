(ns codecloud.languages.css.names
  "The names a style sheet marks, as $ink, .map, or @include center."
  (:require [clojure.string :as string]
            [codecloud.languages.token-names :refer [touching? whole]]))

(defn- declared?
  "As --ink in --ink: #222."
  [token following]
  (and (= ":" (:text following)) (touching? token following)))

(defn- property-of
  "The start of the declaration that `before` are in."
  [before]
  (->> before
       (take-while #(not (contains? #{";" "{" "}"} (:text %))))
       last
       :text))

(defn style-names
  "A bare word names a mixin, function, or animation only where one can
  stand, so text-align: center uses no mixin called center."
  [{:keys [kind text] :as token} [previous before-previous :as before] [following]]
  (let [previous-text (:text previous)
        after? (fn [mark] (and previous (string/ends-with? (:text previous) mark) (touching? previous token)))
        word? (re-matches #"[A-Za-z_][\w-]*" text)
        assigned (fn [names] (if (declared? token following) (map #(assoc % :assigned? true) names) names))
        ;; tokens.$ink reaches $ink through the namespace tokens.
        reached (fn [names]
                  (if (and (= "." previous-text) (after? ".") before-previous (touching? before-previous previous)
                           (re-matches #"[A-Za-z_][\w-]*" (:text before-previous)))
                    (map #(assoc % :through (str (:text before-previous) ".")) names)
                    names))]
    (cond
      (contains? #{:string :comment :number :space} kind) []
      (re-matches #"[.#$@][A-Za-z_-][\w-]*" text) (reached (assigned (whole "" token)))
      (and (re-matches #"--[\w-]+" text) (not (after? "&"))) (assigned (whole "" token))
      (and word? (after? "%")) (whole "%" token)
      (and word? (after? "{") (= "@" (:text before-previous))) (whole "@" token)
      (and word?
           (or (contains? #{"@include" "@mixin" "@function" "@keyframes"} previous-text)
               (and (after? ".") (= "@include" (property-of before)))
               (after? "+")
               (after? "=")
               (and following (= "(" (:text following)) (touching? token following))
               (re-find #"^(?:-[a-z]+-)?animation(?:-name)?$" (or (property-of before) ""))))
      (reached (whole "" token))
      :else [])))

(defn- style-parts
  "As [\"tokens\" \"$ink\"]."
  [written]
  (if-let [[_ namespace-name reached] (re-matches #"([A-Za-z_][\w-]*)\.(.+)" written)]
    [namespace-name reached]
    [written]))

(def naming
  {:in-token style-names
   :parts style-parts
   :named? (fn [written definition-name] (= (peek (style-parts written)) definition-name))})
