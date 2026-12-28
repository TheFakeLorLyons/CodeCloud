(ns codecloud.presentation.forms-state
  "Clojure forms read from the lexer's tokens, for Calva's evaluation
  scopes. A form has :kind, :start with its reader prefixes, :end,
  :closed?, and :children or :text. Zero-based."
  (:require [clojure.string :as string]
            [codecloud.presentation.highlight :as highlight]))

(def ^:private passed-over
  "A discarded form still counts, as one written to be evaluated by hand."
  #{:space :comment :discard})

(def ^:private collection-kinds
  {"(" :list "[" :vector "{" :map "#{" :set "#(" :function})

(defn- positioned-tokens [lines]
  (into []
        (comp (map-indexed (fn [line-index line-tokens]
                             (loop [column 0
                                    remaining line-tokens
                                    kept (transient [])]
                               (if-let [[kind text] (first remaining)]
                                 (recur (+ column (count text))
                                        (rest remaining)
                                        (if (contains? passed-over kind) kept (conj! kept [kind text line-index column])))
                                 (persistent! kept)))))
              cat)
        (highlight/tokenize-lines :clojure lines)))

(defn- token-start [[_kind _text line column]]
  [line column])

(defn- token-end [[_kind text line column]]
  [line (+ column (count text))])

(defn- opener? [[kind text]]
  (and (= :bracket kind) (contains? collection-kinds text)))

(defn- closer? [[kind text]]
  (and (= :bracket kind) (contains? #{")" "]" "}"} text)))

(defn- ends-string? [body]
  (boolean (re-find #"(?:^|[^\\])(?:\\\\)*\"$" body)))

(defn- read-atom
  "[form next-index]. Joins a string the lexer split across lines."
  [tokens index]
  (let [[kind text :as token] (get tokens index)
        atom-form (fn [end closed? next-index]
                    [{:kind :atom :text text :start (token-start token) :end end :closed? closed?} next-index])]
    (if (and (= :string kind)
             (re-find #"^#?\"" text)
             (not (ends-string? (string/replace-first text #"^#?\"" ""))))
      (loop [position (inc index)]
        (let [piece (get tokens position)]
          (cond
            (or (nil? piece) (not= :string (first piece))) (atom-form (token-end (get tokens (dec position))) false position)
            (ends-string? (second piece)) (atom-form (token-end piece) true (inc position))
            :else (recur (inc position)))))
      (atom-form (token-end token) true (inc index)))))

(defn- starts-top-level?
  "A bracket in the first column. A form left open above it ends there."
  [[_kind _text _line column :as token]]
  (and (opener? token) (zero? column)))

(defn- read-form
  "[form next-index]. With `recover?`, an unclosed collection stops before
  a bracket in a first column."
  [tokens index recover?]
  (when-let [token (get tokens index)]
    (cond
      (closer? token) nil

      (= :reader (first token))
      ;; Metadata is a form before the one it marks.
      (let [[target after] (if (= "^" (second token))
                             (when-let [[_metadata after-metadata] (read-form tokens (inc index) recover?)]
                               (read-form tokens after-metadata recover?))
                             (read-form tokens (inc index) recover?))]
        (if target
          [(assoc target :start (token-start token)) after]
          [{:kind :atom :text (second token) :start (token-start token) :end (token-end token) :closed? true} (inc index)]))

      (opener? token)
      (loop [children []
             position (inc index)]
        (let [next-token (get tokens position)
              collection (fn [end closed?]
                           {:kind (get collection-kinds (second token))
                            :start (token-start token)
                            :end end
                            :closed? closed?
                            :children children})]
          (cond
            (or (nil? next-token) (and recover? (starts-top-level? next-token)))
            [(collection (if (seq children) (:end (peek children)) (token-end token)) false) position]

            (closer? next-token) [(collection (token-end next-token) true) (inc position)]
            :else (let [[child after] (read-form tokens position recover?)]
                    (recur (conj children child) after)))))

      :else (read-atom tokens index))))

(defn- forms-of [tokens recover?]
  (let [token-count (count tokens)]
    (loop [forms []
           index 0]
      (if (< index token-count)
        (if-let [[form after] (read-form tokens index recover?)]
          (recur (conj forms form) after)
          (recur forms (inc index)))
        forms))))

(defn read-forms [lines]
  (forms-of (positioned-tokens lines) true))

(defn- at-or-before? [first-position second-position]
  (not (pos? (compare first-position second-position))))

(defn- touches? [{:keys [start end]} position]
  (and (at-or-before? start position) (at-or-before? position end)))

(defn- inside? [{:keys [start end] :as form} position]
  (and (touches? form position) (not= position start) (not= position end)))

(defn form-at
  "The innermost form, else the collection around `position`. Where two
  meet, the one that ends there wins."
  [forms position]
  (when-let [form (first (filter #(touches? % position) forms))]
    (if (and (:children form) (inside? form position))
      (or (form-at (:children form) position) form)
      form)))

(defn- open-at
  "Outermost first."
  [forms position]
  (loop [level forms
         found []]
    (if-let [form (first (filter #(and (:children %) (inside? % position)) level))]
      (recur (:children form) (conj found form))
      found)))

(defn enclosing-at [forms position]
  (peek (open-at forms position)))

(defn closing-brackets
  "What to add after `position` so the text from `start` reads whole."
  [forms start position]
  (let [closers {:list ")" :vector "]" :map "}" :set "}" :function ")"}]
    (->> (open-at forms position)
         (filter #(at-or-before? start (:start %)))
         (map (comp closers :kind))
         reverse
         (apply str))))

(defn- comment-form? [{:keys [kind children]}]
  (and (= :list kind) (= "comment" (:text (first children)))))

(defn top-level-at
  "Else the last form before it on the line. Inside (comment ...), the form within."
  [forms position]
  (let [[line] position
        form (or (first (filter #(touches? % position) forms))
                 (last (filter (fn [{:keys [end]}] (and (= line (first end)) (at-or-before? end position))) forms)))]
    (if (and form (comment-form? form) (inside? form position))
      (or (first (filter #(touches? % position) (rest (:children form)))) form)
      form)))

(defn namespace-at
  "The last ns or in-ns before `position`, else the file's first."
  [forms position]
  (let [named (keep (fn [{:keys [kind children start]}]
                      (when (= :list kind)
                        (let [[head target] children]
                          (when (and (contains? #{"ns" "in-ns"} (:text head)) (= :atom (:kind target)))
                            [start (:text target)]))))
                    forms)]
    (second (or (last (filter #(at-or-before? (first %) position) named))
                (first named)))))

(defn namespace-form [forms]
  (some (fn [{:keys [kind children closed?] :as form}]
          (when (and (= :list kind) closed? (= "ns" (:text (first children))))
            form))
        forms))

(defn form-text [lines {[start-line start-column] :start [end-line end-column] :end}]
  (if (= start-line end-line)
    (subs (nth lines start-line) start-column end-column)
    (string/join "\n" (concat [(subs (nth lines start-line) start-column)]
                              (subvec lines (inc start-line) end-line)
                              [(subs (nth lines end-line) 0 end-column)]))))

(defn complete? [lines]
  (every? :closed? (forms-of (positioned-tokens lines) false)))
