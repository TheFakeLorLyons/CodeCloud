(ns codecloud.languages.page-docs
  "What a file says it is for, from the docstring or comment it opens with.
  Leaves out licenses, tool settings, and rules of dashes."
  (:require [clojure.string :as string]))

(def ^:private setting-line
  "May stand above the description, as a shebang, a doctype, or an include guard."
  #"(?i)^\s*(?:#!|<!doctype|<\?xml|<html\b|<head>|@charset\b|[\"']use \w+[\"']|#\s*pragma once|#\s*(?:ifndef|define)\s+\w+\s*$|set -)")

(defn- opening-lines
  "[comment-lines code-tokens]."
  [tokens preamble]
  (loop [remaining (partition-by :line (remove #(= :space (:kind %)) tokens))
         comments []]
    (let [[{:keys [line continues?]} :as line-tokens] (first remaining)
          text (string/join " " (map :text line-tokens))]
      (cond
        (and line (or (re-find setting-line text) (and preamble (re-find preamble text)))) (recur (rest remaining) comments)
        (and line (every? #(= :comment (:kind %)) line-tokens))
        (recur (rest remaining) (conj comments {:line line :text text :continues? continues?}))
        :else {:comments comments :code (mapcat identity remaining)}))))

(defn- blocks
  "Splits comments at blank lines."
  [comments]
  (reduce (fn [found {:keys [line continues?] :as comment-line}]
            (let [previous (peek (peek found))]
              (if (and previous (or continues? (= line (inc (:line previous)))))
                (conj (pop found) (conj (peek found) comment-line))
                (conj found [comment-line]))))
          []
          comments))

(defn- without-marks [text]
  (-> text
      (string/replace #"\s*(?:\*+/|-->)\s*$" "")
      (string/replace #"^\s*(?:/\*+!?|\*+(?!\S)|//+!?|#+'?|<!--+|;+)\s?" "")
      string/trim
      (string/replace #"^[@\\](?:file|fileoverview|overview|brief|description|desc|mainpage)\b\s*" "")))

(def ^:private noise
  "For a tool or a reader of the source."
  #"(?i)^(?:-\*-.*|vim?:.*|(?:en)?coding[:=].*|eslint\b.*|js[hl]int\b.*|globals? .*|prettier-ignore.*|shellcheck .*|pylint:.*|type:.*|noqa\b.*|@[a-z-]+\b.*|sourceMappingURL.*|[^\w\s]{3,}|[\w-]+\.\w{1,4})$")

(defn- without-indentation
  "The first line has none, as in a docstring."
  [[first-line & more-lines]]
  (let [indentation (fn [text] (count (re-find #"^\s*" text)))
        shared (reduce min 1000 (map indentation (remove string/blank? more-lines)))]
    (cons (string/triml (or first-line "")) (map #(subs % (min shared (count %))) more-lines))))

(def ^:private boilerplate
  "On the file's license, author, or making."
  #"(?i)copyright|\blicen[cs]ed?\b|SPDX-|all rights reserved|\(c\) \d{4}|implied warrant|without warranty|permission is hereby|released under|^authors?\b|(?:file|automatically|is|was) generated|^generated |do not edit|^<reference\b")

(defn- description
  "nil when only boilerplate or noise is left."
  [lines]
  (let [paragraphs (->> (map string/trimr lines)
                        (remove #(re-matches noise %))
                        (partition-by string/blank?)
                        (map #(string/join "\n" %))
                        (remove #(or (string/blank? %) (re-find boilerplate %))))]
    (when (seq paragraphs)
      (string/join "\n\n" paragraphs))))

(defn- docstring [code]
  (let [{first-line :line} (first code)
        string-tokens (take-while #(and (= :string (:kind %)) (or (:continues? %) (= first-line (:line %)))) code)]
    (when (seq string-tokens)
      (let [text-of (reduce (fn [found {:keys [line text]}] (update found line str text)) {} string-tokens)
            text (string/join "\n" (map #(get text-of % "") (range first-line (inc (:line (last string-tokens))))))]
        (when-let [[_ _marks inside] (re-matches #"(?s)[a-zA-Z]{0,2}(\"\"\"|'''|\"|')(?:\\\n)?(.*?)\1" text)]
          (description (without-indentation (string/split-lines inside))))))))

(defn page-doc
  "nil when the file says nothing of itself. A comment right above one of its
  `definitions` belongs to that. The rules, all optional:

  :docstring?      the file can open with a string that describes it
  :doc-lines       (fn [lines]) giving a comment's lines about the file
  :file-comment?   (fn [comment]) for one about the file wherever it stands
  :item-comment?   (fn [comment]) for one about what is below it
  :preamble        a pattern for lines that may stand above the description,
                   as Java's imports
  :first-speaks?   the comment above the first definition describes the file

  A comment is [{:line :text}]."
  [{:keys [docstring? doc-lines file-comment? item-comment? preamble first-speaks?]
    :or {doc-lines identity file-comment? (constantly false) item-comment? (constantly false)}}
   tokens definitions]
  (let [{:keys [comments code]} (opening-lines tokens preamble)
        defined-lines (into #{} (map :line) definitions)
        line-below (fn [block] (inc (:line (peek block))))
        above-first? (fn [block] (and first-speaks? (= (line-below block) (:line (first definitions)))))
        about-definition? (fn [block] (and (contains? defined-lines (line-below block)) (not (above-first? block))))
        with-blank-lines (fn [block]
                           (let [text-of (into {} (map (juxt :line :text)) block)]
                             (map #(without-marks (get text-of % "")) (range (:line (first block)) (inc (:line (peek block)))))))]
    (or (when docstring? (docstring code))
        (some (comp description doc-lines with-blank-lines)
              (sort-by (complement (some-fn file-comment? above-first?))
                       (remove #(or (about-definition? %) (item-comment? %)) (blocks comments)))))))
