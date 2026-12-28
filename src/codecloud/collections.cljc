(ns codecloud.collections
  "Small helpers clojure.core leaves out."
  (:require [clojure.string :as string]))

(defn distinct-by
  "The first item for each `key-fn` value, in order."
  [key-fn items]
  (let [seen-keys (volatile! (transient #{}))]
    (persistent!
     (reduce (fn [kept-items item]
               (let [item-key (key-fn item)]
                 (if (contains? @seen-keys item-key)
                   kept-items
                   (do (vswap! seen-keys conj! item-key)
                       (conj! kept-items item)))))
             (transient [])
             items))))

(defn same-values?
  "By identity, for what takes long to compare, such as every file's text."
  [values others]
  (and (= (count values) (count others))
       (every? true? (map identical? values others))))

(defn trimmed
  "nil for what holds no text."
  [value]
  (not-empty (string/trim (str value))))

(defn clamp [low high value]
  (max low (min high value)))

(defn spoken-list
  "As a, b, and c, or with `conjunction` in place of and."
  ([items] (spoken-list items "and"))
  ([items conjunction]
   (let [items (vec items)]
     (case (count items)
       0 ""
       1 (str (first items))
       2 (str (first items) " " conjunction " " (second items))
       (str (string/join ", " (pop items)) ", " conjunction " " (peek items))))))
