(ns codecloud.languages.runs
  "The colored runs a minimap draws, by row of code. The host works out
  each file's, so the view can draw far pages without their text."
  (:require [clojure.string :as string]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]))

(def kinds
  "In the order the shader numbers them. Constants share the color of numbers."
  [:text :comment :string :keyword :number :special :definition :reader :bracket :discard])

(def ^:private kind-index
  (let [indexes (zipmap kinds (range))]
    (assoc indexes :constant (:number indexes))))

(def runs-per-row 15)

;; Rows

(defn placed-tokens
  "[[kind text column]], tabs turned into spaces."
  [tokens]
  (loop [remaining tokens
         column 0
         placed []]
    (if-let [[kind text] (first remaining)]
      (let [shown (source/expand-tabs text column)]
        (recur (rest remaining) (+ column (count shown)) (conj placed [kind shown column])))
      placed)))

(defn row-tokens
  "The tokens of each row a wrapped line takes. Later rows begin with its indent."
  [placed {:keys [breaks indent]}]
  (let [starts (into [0] breaks)
        indentation [:space (apply str (repeat indent " "))]]
    (map-indexed
     (fn [segment start]
       (let [end (get starts (inc segment))
             pieces (keep (fn [[kind shown column]]
                            (let [from (max start column)
                                  to (cond-> (+ column (count shown)) end (min end))]
                              (when (< from to)
                                [kind (subs shown (- from column) (- to column))])))
                          placed)]
         (if (or (zero? segment) (zero? indent)) (vec pieces) (into [indentation] pieces))))
     starts)))

;; Runs

(defn- advance-column [column text]
  (if (string/includes? text "\t")
    (+ column (count (source/expand-tabs text column)))
    (+ column (count text))))

(defn- capped-runs
  "When there are too many, the last one kept covers the rest."
  [runs width most-runs]
  (let [[last-start last-length] (peek runs)
        clipped (if (<= (+ (or last-start 0) (or last-length 0)) width)
                  runs
                  (into []
                        (comp (filter (fn [[start]] (< start width)))
                              (map (fn [[start length kind-number]]
                                     [start (min length (- width start)) kind-number])))
                        runs))]
    (if (<= (count clipped) most-runs)
      clipped
      (let [kept (subvec clipped 0 (dec most-runs))
            [first-start _ kind-number] (nth clipped (dec most-runs))
            [last-start last-length] (peek clipped)]
        (conj kept [first-start (- (+ last-start last-length) first-start) kind-number])))))

(defn row-runs
  "[[start-column length kind-number]], neighbors of one kind merged."
  [tokens width most-runs]
  (loop [remaining (seq tokens)
         column 0
         runs []]
    (if remaining
      (let [[kind text] (first remaining)]
        (if (= :space kind)
          (recur (next remaining) (advance-column column text) runs)
          (let [length (count text)
                kind-number (get kind-index kind 0)
                [last-start last-length last-kind] (peek runs)
                touching? (and last-kind (= last-kind kind-number) (= (+ last-start last-length) column))]
            (recur (next remaining)
                   (+ column length)
                   (if touching?
                     (conj (pop runs) [last-start (+ last-length length) kind-number])
                     (conj runs [column length kind-number]))))))
      (capped-runs runs width most-runs))))

;; Runs as text, the lightest thing to send for a whole cloud. Each row has
;; its number of runs, then each run's start, length, and kind, one character
;; for each number.

(def ^:private first-character
  "Stands for 0. The quote before it is one JSON would escape."
  35)

(defn- text-builder []
  #?(:clj (StringBuilder.) :cljs #js []))

(defn- add-number! [builder number]
  #?(:clj (.append ^StringBuilder builder (char (+ (long number) (long first-character))))
     :cljs (.push ^js builder (+ number first-character))))

(defn- built-text [builder]
  #?(:clj (str builder)
     :cljs (let [most-at-once 8192 ; far fewer than a call may take
                 ^js numbers builder]
             (loop [start 0
                    text ""]
               (if (< start (.-length numbers))
                 (recur (+ start most-at-once)
                        (str text (.apply js/String.fromCharCode nil (.slice numbers start (+ start most-at-once)))))
                 text)))))

(defn- add-row! [builder tokens]
  (let [runs (row-runs tokens source/wrap-width runs-per-row)]
    (add-number! builder (count runs))
    (run! (fn [run] (run! #(add-number! builder %) run)) runs)))

(defn number-at
  "The number written at `index`."
  [rows-text index]
  (- #?(:clj (int (.charAt ^String rows-text (int index))) :cljs (.charCodeAt rows-text index))
     first-character))

(defn rows-text
  "The runs of every row as text, `runs-per-row` to a row. A file without
  lines has one."
  [language-id lines wrapped-lines]
  (let [builder (text-builder)
        token-lines (lexer/tokenize-lines (catalog/lexicon-for language-id) lines)]
    (if (empty? token-lines)
      (add-row! builder [])
      (dotimes [index (count token-lines)]
        (let [tokens (nth token-lines index)]
          (if-let [wrapping (get wrapped-lines (inc index))]
            (run! #(add-row! builder %) (row-tokens (placed-tokens tokens) wrapping))
            (add-row! builder tokens)))))
    (built-text builder)))
