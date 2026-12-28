(ns codecloud.languages.r.names
  "The names R code writes, as read.csv, dice::roll, or self$draw."
  (:require [clojure.string :as string]
            [codecloud.languages.token-names :refer [found-in]]))

(defn r-name
  "As read.csv, `my name` without its marks, or %||%. nil for anything else."
  [{:keys [kind text]}]
  (when (contains? #{:text :definition} kind)
    (cond
      (re-find #"^[A-Za-z.\u00AA-\uFFDC]" text) text
      (re-find #"^`.+`$" text) (subs text 1 (dec (count text)))
      (re-find #"^%.+%$" text) text)))

(def ^:private naming-calls
  "Their first argument names a class or function in a string, as new(\"Maze\")."
  #{"new" "do.call" "match.fun" "setMethod" "setValidity"})

(defn- r-member
  "As self$draw, or $draw after something without a name."
  [member before]
  (loop [remaining before
         chain member]
    (let [[joiner owner] remaining
          reached (str (:text joiner) chain)]
      (cond
        (not (contains? #{"$" "@"} (:text joiner))) chain
        (r-name owner) (recur (drop 2 remaining) (str (r-name owner) reached))
        :else reached))))

(defn- replaced?
  "As width(maze) <- 3, which calls `width<-`."
  [after]
  (loop [remaining after
         depth 0]
    (let [{:keys [kind text]} (first remaining)
          deeper (if (= :bracket kind) (if (contains? #{"(" "[" "{"} text) (inc depth) (dec depth)) depth)]
      (cond
        (empty? remaining) false
        (pos? deeper) (recur (rest remaining) deeper)
        :else (contains? #{"<-" "<<-"} (:text (second remaining)))))))

(defn- r-names
  [{:keys [kind text start] :as token} [{previous-text :text} {earlier-text :text} :as before] [{following-text :text} :as after]]
  (let [written (r-name token)
        named (fn [definition-name]
                (let [marks (if (string/starts-with? text "`") 1 0)]
                  [{:name definition-name :start (+ start marks) :end (- (+ start (count text)) marks)}]))]
    (cond
      (and (= :string kind) (= "(" previous-text) (contains? naming-calls earlier-text))
      (found-in #"^[\"']([^\"']+)[\"']$" "" token)
      (or (nil? written) (contains? #{"::" ":::"} following-text)) []
      (contains? #{"::" ":::"} previous-text)
      (map #(assoc % :through (str earlier-text "::")) (named written))
      (contains? #{"$" "@"} previous-text) (map #(assoc % :member? true) (named (r-member written before)))
      (or (contains? #{"=" "<-" "<<-"} following-text) (contains? #{"->" "->>"} previous-text))
      (map #(assoc % :assigned? true) (named written))
      (and (= "(" following-text) (replaced? after)) (named (str written "<-"))
      :else (named written))))

(defn- r-parts [written]
  (string/split written #"[$@]"))

(defn- r-named?
  "Dice$roll for dice$roll, and the method area,Maze for area."
  [written definition-name]
  (let [parts (r-parts written)]
    (or (= written definition-name)
        (if (next parts)
          (string/ends-with? definition-name (str "$" (peek parts)))
          (string/starts-with? definition-name (str written ","))))))

(def naming {:in-token r-names :parts r-parts :named? r-named?})
