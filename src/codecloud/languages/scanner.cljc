(ns codecloud.languages.scanner
  "Token streams for adapters, {:kind :text :line :column} from one, lexed
  as highlighting is."
  (:require [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]))

(defn- marked-continuation [placed]
  (if-let [index (first (keep-indexed (fn [index token] (when-not (= :space (:kind token)) index)) placed))]
    (assoc-in placed [index :continues?] true)
    placed))

(defn token-stream
  "Space and comments included. :continues? marks a line that starts inside
  a string or comment."
  [language-id text-lines]
  (into []
        cat
        (map (fn [line-number {:keys [tokens continued?]}]
               (let [placed (first (reduce (fn [[placed column] [kind text]]
                                             [(conj placed {:kind kind :text text :line line-number :column column})
                                              (+ column (count text))])
                                           [[] 1]
                                           tokens))]
                 (if continued? (marked-continuation placed) placed)))
             (iterate inc 1)
             (lexer/tokenize-lines-marked (catalog/lexicon-for language-id) text-lines))))

(defn significant
  "Without space and comments."
  [tokens]
  (filterv #(not (contains? #{:space :comment} (:kind %))) tokens))

(defn unquoted [text]
  (let [quote-characters #{"\"" "'" "`"}
        first-character (subs text 0 (min 1 (count text)))]
    (if (and (>= (count text) 2)
             (contains? quote-characters first-character)
             (= first-character (subs text (dec (count text)))))
      (subs text 1 (dec (count text)))
      text)))

(defn token-at [tokens index]
  (when (< -1 index (count tokens)) (nth tokens index)))

(defn token-is? [tokens index kind text]
  (let [token (token-at tokens index)]
    (and (= kind (:kind token)) (= text (:text token)))))
