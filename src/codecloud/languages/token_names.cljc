(ns codecloud.languages.token-names
  "Names made from tokens, for languages that mark theirs."
  (:require [clojure.string :as string]))

(defn found-in
  "The pattern's first group is the name. `mark` goes before it."
  [pattern mark {:keys [text start]}]
  (loop [from 0
         found []]
    (if-let [[matched named] (re-find pattern (subs text from))]
      (let [at (+ from (string/index-of (subs text from) matched) (string/index-of matched named))]
        (recur (+ at (count named))
               (conj found {:name (str mark named) :start (+ start at) :end (+ start at (count named))})))
      found)))

(defn whole [mark {:keys [text start]}]
  [{:name (str mark text) :start start :end (+ start (count text))}])

(defn touching?
  "Nothing stands between them."
  [token following]
  (= (+ (:start token) (count (:text token))) (:start following)))
