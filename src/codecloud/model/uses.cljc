(ns codecloud.model.uses
  "Where a definition is used. Clojure goes through aliases and refers,
  other languages by name outside strings and comments."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.names :as names]
            [codecloud.model.parse :as parse]
            [codecloud.model.source :as source]))

(defn last-word
  "A line that uses the name has this word of it, where level.draw() uses
  Level::draw."
  [identifier]
  (or (re-find #"[\w-]+(?=\W*$)" identifier) ""))

(defn- marked-places
  "Uses of a marked name, as .map in class=\"cell map\"."
  [language-id token-lines identifier]
  (let [wanted (names/used-as language-id identifier)
        ;; Most lines lack the word, which spares reading their names.
        word (last-word wanted)
        has-word? (fn [line-index]
                    (some (fn [[_kind token-text]] (string/includes? token-text word)) (get token-lines line-index)))]
    (for [[line-index line-names] (names/names-on-lines language-id token-lines has-word?)
          {:keys [name start assigned?]} line-names
          :when (and (= wanted name) (not assigned?))]
      {:line (inc line-index) :column (inc start)})))

(defn- whole-token-places [language-id token-lines identifier]
  (let [qualified-ending (str "/" identifier)
        qualified-names? (:qualified-names? (catalog/language language-id))
        names-it? (fn [[kind token-text]]
                    (and (= :text kind)
                         (or (= identifier token-text)
                             (and qualified-names? (string/ends-with? token-text qualified-ending)))))]
    (into []
          (comp (map-indexed (fn [line-index tokens]
                               (loop [column 0
                                      remaining tokens
                                      found []]
                                 (if-let [[_kind token-text :as token] (first remaining)]
                                   (recur (+ column (count token-text))
                                          (rest remaining)
                                          (if (names-it? token)
                                            (conj found {:line (inc line-index) :column (inc column)})
                                            found))
                                   found))))
                cat)
          token-lines)))

(defn named-places [language-id text identifier]
  (let [token-lines (lexer/tokenize-lines (catalog/lexicon-for language-id)
                                          (source/split-lines (source/normalize-text text)))]
    (vec (if (names/marked? language-id)
           (marked-places language-id token-lines identifier)
           (whole-token-places language-id token-lines identifier)))))

(defn- clojure-namespace? [page]
  (and (= :namespace (:kind page)) (= :clojure (:language page))))

(defn- module-targets
  "The strings a Clojure file requires any of `page-paths` by."
  [path text page-paths]
  (let [wanted (set page-paths)
        directory (source/directory-of path)]
    (into []
          (comp (filter :js-module?)
                (map :target)
                (filter #(contains? wanted (source/joined directory %)))
                (distinct))
          (:requirements (parse/analyze-file path text)))))

(defn- without-declaration
  "A definition can begin at an attribute, lines above its name."
  [found {:keys [line end-line]}]
  (let [declaring (some #(when (<= line (:line %) (or end-line line)) (:line %)) found)]
    (into [] (remove #(= declaring (:line %))) found)))

(defn places
  "[{:line :column}], one-based."
  [{:keys [path language text]} page definition]
  (let [file-language (or language :plain)
        {definition-name :name declared-path :path} definition
        by-name (fn []
                  (cond-> (named-places file-language text definition-name)
                    (= path declared-path) (without-declaration definition)))]
    (cond
      (not= :clojure file-language) (by-name)
      (clojure-namespace? page) (parse/uses-of path text (:namespace page) definition-name)
      :else (let [targets (module-targets path text (map :path (:files page)))]
              (if (seq targets)
                (->> targets
                     (mapcat #(parse/uses-of path text % definition-name))
                     distinct
                     (sort-by (juxt :line :column))
                     vec)
                (by-name))))))
