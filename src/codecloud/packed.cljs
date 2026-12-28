(ns codecloud.packed
  "Clojure data as JSON text, faster than EDN for snapshots and facts.
  Keywords and shared key sets are written once. Drops metadata and
  sorting, as EDN does."
  (:require [cljs.reader :as reader]))

;; Everything but strings, numbers, booleans, and nil is an array that starts
;; with one of these, or for a map with the index of its keys.
(def ^:private keyword-tag -1)
(def ^:private vector-tag -2)
(def ^:private list-tag -3)
(def ^:private set-tag -4)
(def ^:private mixed-map-tag -5)
(def ^:private edn-tag -6)

;; Writing

(defn- index-in [^js indexes ^js items item-key item]
  (let [known (.get indexes item-key)]
    (if (undefined? known)
      (let [index (.-length items)]
        (.set indexes item-key index)
        (.push items item)
        index)
      known)))

(defn- keyword-index [^js writing found]
  (let [text (.-fqn ^cljs.core/Keyword found)]
    (index-in (.-keywordIndexes writing) (.-keywords writing) text text)))

(declare packed)

(defn- packed-items [writing tag items]
  (reduce (fn [^js written item] (.push written (packed writing item)) written) #js [tag] items))

(defn- packed-map [^js writing entries]
  (if (every? keyword? (keys entries))
    (let [key-indexes #js []
          written #js [0]]
      (reduce-kv (fn [_ entry-key value]
                   (.push key-indexes (keyword-index writing entry-key))
                   (.push written (packed writing value))
                   nil)
                 nil
                 entries)
      (aset written 0 (index-in (.-shapeIndexes writing) (.-shapes writing) (.join key-indexes " ") key-indexes))
      written)
    (reduce-kv (fn [^js written entry-key value]
                 (.push written (packed writing entry-key) (packed writing value))
                 written)
               #js [mixed-map-tag]
               entries)))

(defn- packed [writing value]
  (cond
    (nil? value) nil
    (or (string? value) (boolean? value)) value
    (and (number? value) (js/isFinite value)) value
    (keyword? value) #js [keyword-tag (keyword-index writing value)]
    (map? value) (packed-map writing value)
    (vector? value) (packed-items writing vector-tag value)
    (set? value) (packed-items writing set-tag value)
    (sequential? value) (packed-items writing list-tag value)
    :else #js [edn-tag (pr-str value)]))

(defn write [value]
  (let [writing #js {:keywords #js [] :keywordIndexes (js/Map.) :shapes #js [] :shapeIndexes (js/Map.)}
        written (packed writing value)]
    (js/JSON.stringify #js [(.-keywords writing) (.-shapes writing) written])))

;; Reading

(declare unpacked)

(defn- unpacked-items [^js written keywords shapes]
  (let [item-count (dec (.-length written))
        items (js/Array. item-count)]
    (dotimes [index item-count]
      (aset items index (unpacked (aget written (inc index)) keywords shapes)))
    items))

(defn- map-of [^js entries]
  (let [most-listed 8 ; past this many keys Clojure hashes a map
        entry-count (quot (.-length entries) 2)]
    (if (<= entry-count most-listed)
      (PersistentArrayMap. nil entry-count entries nil)
      (.fromArray PersistentHashMap entries true))))

(defn- unpacked-map [^js written keywords ^js shape shapes]
  (let [key-count (.-length shape)
        entries (js/Array. (* 2 key-count))]
    (dotimes [index key-count]
      (aset entries (* 2 index) (aget keywords (aget shape index)))
      (aset entries (inc (* 2 index)) (unpacked (aget written (inc index)) keywords shapes)))
    (map-of entries)))

(defn- unpacked [written keywords shapes]
  (if-not (array? written)
    written
    (let [tag (aget written 0)]
      (if (>= tag 0)
        (unpacked-map written keywords (aget shapes tag) shapes)
        (case tag
          -1 (aget keywords (aget written 1))
          -2 (.fromArray PersistentVector (unpacked-items written keywords shapes) true)
          -3 (apply list (unpacked-items written keywords shapes))
          -4 (set (unpacked-items written keywords shapes))
          -5 (map-of (unpacked-items written keywords shapes))
          -6 (reader/read-string (aget written 1)))))))

(defn read [text]
  (let [^js parsed (js/JSON.parse text)]
    (unpacked (aget parsed 2) (.map (aget parsed 0) (fn [keyword-name] (keyword keyword-name))) (aget parsed 1))))
