(ns codecloud.languages.rust.names
  "The names Rust code writes, as Level::draw or level!, with the paths
  that reach them."
  (:require [clojure.string :as string]))

(defn rust-name
  "Without r#. nil for anything else."
  [{:keys [kind text]}]
  (when (and (contains? #{:text :definition} kind) (not= "_" text))
    (second (re-find #"^(?:r#)?([A-Za-z_\u00AA-\uFFDC].*)" text))))

(defn rust-segment
  "A name, or a word such as crate, or nil."
  [{:keys [kind text] :as token}]
  (or (rust-name token)
      (when (or (= :keyword kind) (contains? #{"crate" "super" "self" "Self"} text)) text)))

(defn rust-macro
  "As level!, or nil."
  [{:keys [kind text]}]
  (when (and (= :reader kind) (string/ends-with? text "!") (not= "#!" text)) text))

(defn rust-type?
  "By its case, which modules and functions never have."
  [written]
  (boolean (re-find #"^[A-Z]" written)))

(defn rust-implemented
  "As [\"level\" \"Level\"], from the tokens between impl or trait and {. A
  slice goes by the first type in it."
  [header]
  (let [deeper (fn [depth {:keys [text]}] (case text "<" (inc depth) ">" (dec depth) depth))
        ;; [depth token following], with the types' arguments still inside.
        laid-out (map vector (reductions deeper 0 header) header (concat (rest header) [nil]))
        outside (take-while #(not= "where" (:text (second %))) (filter #(zero? (first %)) laid-out))
        after-for (drop 1 (drop-while (fn [[_ {:keys [text]} following]] (not (and (= "for" text) (not= "<" (:text following))))) outside))
        path-in (fn [placed]
                  (let [[start & after] (drop-while (complement rust-segment) (map second placed))]
                    (when start
                      (loop [segments [(rust-segment start)]
                             [joiner following & further] after]
                        (if (and (= "::" (:text joiner)) (rust-segment following))
                          (recur (conj segments (rust-segment following)) further)
                          segments)))))]
    (or (path-in after-for) (path-in outside))))

(defn- rust-owner
  "The type whose impl or trait is around, or nil when it is out of reach."
  [before]
  (let [furthest 6000]
    (loop [remaining (take furthest before)
           closed 0]
      (when-let [{:keys [kind text]} (first remaining)]
        (cond
          (not= :bracket kind) (recur (rest remaining) closed)
          (contains? #{"}" ")" "]"} text) (recur (rest remaining) (inc closed))
          (pos? closed) (recur (rest remaining) (dec closed))
          :else (let [header (reverse (take-while #(not (contains? #{"{" "}" ";"} (:text %))) (rest remaining)))
                      after-head (drop-while #(not (contains? #{"impl" "trait"} (:text %))) header)]
                  (if (and (= "{" text) (seq after-head) (not-any? #(contains? #{"fn" "let" "="} (:text %)) header))
                    (peek (rust-implemented (rest after-head)))
                    (recur (rest remaining) closed))))))))

(defn- rust-used-through
  "As [\"crate\" \"level\"] for Theme in use crate::{level::{Level,
  Theme}}, or nil outside a use."
  [before]
  (loop [remaining before
         segments ()
         passing? false ; over the names before this one in its braces
         closed 0]
    (let [{:keys [text] :as token} (first remaining)]
      (cond
        (= "use" text) (vec segments)
        (= "}" text) (when passing? (recur (rest remaining) segments true (inc closed)))
        (= "{" text) (recur (rest remaining) segments (pos? closed) (max 0 (dec closed)))
        (= "," text) (recur (rest remaining) segments true closed)
        (and (= "::" text) passing?) (recur (rest remaining) segments true closed)
        (= "::" text) (if-let [segment (rust-segment (second remaining))]
                        (recur (drop 2 remaining) (cons segment segments) false closed)
                        (recur (rest remaining) segments false closed))
        (and passing? (or (contains? #{"*" "as" "_"} text) (rust-segment token))) (recur (rest remaining) segments true closed)))))

(defn- rust-path-before
  "As [\"crate\" \"level\"] for draw in crate::level::draw."
  [before]
  (loop [[joiner owner & further] before
         segments ()]
    (if (and (= "::" (:text joiner)) (rust-segment owner))
      (recur further (cons (rust-segment owner) segments))
      (vec segments))))

(defn- rust-cast
  "As Draw for <Level as Draw>::draw, Ring for Ring::<u8>::new, and T for
  one only the compiler could tell."
  [before]
  (loop [[{:keys [text] :as token} & [joiner owner :as further]] before
         depth 0
         named nil]
    (cond
      (nil? token) "T"
      (= ">" text) (recur further (inc depth) named)
      (and (= "<" text) (< 1 depth)) (recur further (dec depth) named)
      (= "<" text) (or (when (= "::" (:text joiner)) (rust-name owner)) named "T")
      (and (= 1 depth) (= "as" text)) named
      ;; The nearest name outside any arguments is the last of its path.
      (= 1 depth) (recur further depth (or named (rust-name token)))
      :else (recur further depth named))))

(defn- rust-names
  "A module keeps its ::, so a local called level isn't one. Members come
  with their type, as Level::draw, also for self.draw() in its impl."
  [{:keys [text start] :as token} [{previous-text :text} owner beyond :as before] [{following-text :text} {further-text :text}]]
  (let [macro (rust-macro token)
        ;; A function can have a type's name, as in convert::str().
        own-name (or macro (rust-name token) (when (= "::" previous-text) (rust-segment token)))
        used-through (when (and own-name (not= "." previous-text)) (rust-used-through before))
        path (or used-through (rust-path-before before))
        named (fn [written through]
                [{:name written :through (apply str (map #(str % "::") through)) :start start :end (+ start (count text))}])
        module? (and (= "::" following-text) (not= "<" further-text) (not (rust-type? (or own-name ""))))
        member-of-self? (and (= "self" (:text owner)) (not= "." (:text beyond)) (contains? #{"(" "::"} following-text))]
    (cond
      (nil? own-name) []
      (= "macro_rules!" previous-text) (named (str own-name "!") [])
      (= "mod" previous-text) (named (str own-name "::") [])
      (= "." previous-text) (if-let [type-name (when member-of-self? (rust-owner before))]
                              (named (str type-name "::" own-name) [])
                              (named (str (if (= "self" (:text owner)) "self" (rust-name owner)) "." own-name) []))
      (= "Self" (peek path)) (named (str (or (rust-owner before) "Self") "::" own-name) [])
      module? (named (str own-name "::") path)
      (and (= "::" previous-text) (= ">" (:text owner))) (named (str (rust-cast (rest before)) "::" own-name) [])
      (and (seq path) (rust-type? (peek path))) (named (str (peek path) "::" own-name) (pop path))
      :else (named own-name path))))

(defn- rust-named?
  "Without an import to settle it: Level::draw for level.draw, a test's own
  names inside its module, and an enum for its variant."
  [written definition-name]
  (let [[owner own-name :as parts] (take-last 2 (re-seq #"[^:.]+" written))
        [defining last-name] (take-last 2 (cons nil (re-seq #"[^:]+" definition-name)))
        in-type? (and defining (rust-type? defining))
        any-type? (or (string/includes? written ".") (and own-name (re-matches #"Self|[A-Z]" owner)))]
    (cond
      (string/ends-with? written "::") false
      any-type? (and in-type? (= (last parts) last-name))
      (nil? own-name) (and (= owner last-name) (not in-type?))
      (not (rust-type? owner)) (and (= own-name last-name) (not in-type?))
      (= last-name own-name) (= owner defining)
      :else (and (re-find #"^[A-Z](?:$|.*[a-z])" own-name) (= owner last-name)))))

(defn- rust-parts
  "As [\"level::\" \"draw\"]."
  [written]
  (into (if (string/starts-with? written ".") [""] []) (re-seq #"[^:.]+(?:::)?" written)))

(defn- rust-used-as
  "As helper for tests::helper."
  [definition-name]
  (let [[owner own-name :as parts] (take-last 2 (string/split definition-name #"::"))]
    (if (and own-name (not (rust-type? owner))) own-name (string/join "::" parts))))

(def naming
  {:in-token rust-names
   ;; A use statement or an impl may begin far above a name.
   :reads-back? true
   :parts rust-parts
   :named? (fn [written definition-name] (or (= written definition-name) (rust-named? written definition-name)))
   :used-as rust-used-as})
