(ns codecloud.presentation.inspection
  "What the inspect key lights from the token under the pointer: a defined
  name, a bracket and its partner, and in a Lisp the form a keyword or
  reader mark names or a literal's surroundings. Places are zero-based."
  (:require [codecloud.presentation.editing-state :as editing-state]))

(def ^:private name-kinds #{:text :special :definition})

(def ^:private literal-kinds #{:number :string :constant})

(def ^:private passed-kinds
  "Kinds that stand between forms without being one."
  #{:space :comment})

(def ^:private closing-texts #{")" "]" "}"})

(def ^:private reach-lines
  "Lines a search for a partner or a following form goes before giving
  up, so a file whose brackets never close cannot stall a frame."
  400)

(defn line-text
  [token-lines line]
  (apply str (map second (get token-lines line))))

(defn character-at-visual
  "Index of the character of `text` drawn across screen column `visual`,
  a tab reaching the next multiple of `tab-size`, or the text's length
  past its end."
  [text visual tab-size]
  (loop [index 0]
    (if (and (< index (count text)) (<= (editing-state/visual-column text (inc index) tab-size) visual))
      (recur (inc index))
      index)))

(defn- located-line
  "The tokens of line `line`, each as {:line :index :start :end :kind
  :text}."
  [token-lines line]
  (loop [tokens (get token-lines line)
         index 0
         column 0
         located []]
    (if-let [[kind text] (first tokens)]
      (recur (rest tokens) (inc index) (+ column (count text))
             (conj located {:line line :index index :start column :end (+ column (count text)) :kind kind :text text}))
      located)))

(defn token-at
  "The token whose characters hold `position`, with its place, or nil past
  the end of its line."
  [token-lines [line column]]
  (some #(when (and (<= (:start %) column) (< column (:end %))) %) (located-line token-lines line)))

(defn name-token?
  "True for a token that names something, a symbol in Clojure."
  [token]
  (contains? name-kinds (:kind token)))

(defn- place [token]
  [(:line token) (:index token)])

(defn- tokens-after
  "The tokens after `token`, in order, as far as `reach-lines` lines on."
  [token-lines {:keys [line index]}]
  (let [last-line (min (dec (count token-lines)) (+ line reach-lines))]
    (concat (drop (inc index) (located-line token-lines line))
            (mapcat #(located-line token-lines %) (range (inc line) (inc last-line))))))

(defn- tokens-before
  "The tokens before `token`, nearest first, as far as `reach-lines` lines
  back."
  [token-lines {:keys [line index]}]
  (let [first-line (max 0 (- line reach-lines))]
    (concat (reverse (take index (located-line token-lines line)))
            (mapcat #(reverse (located-line token-lines %)) (range (dec line) (dec first-line) -1)))))

(defn- closing? [{:keys [kind text]}]
  (and (= :bracket kind) (contains? closing-texts text)))

(defn- opening? [{:keys [kind] :as token}]
  (and (= :bracket kind) (not (closing? token))))

(defn- unmatched
  "The first token of `tokens` that `wanted?` accepts with as many
  brackets opened as closed before it, `deeper?` saying which brackets
  open a level as the tokens run, or nil within reach."
  [tokens wanted? deeper?]
  (loop [remaining tokens
         depth 0]
    (when-let [token (first remaining)]
      (cond
        (and (zero? depth) (wanted? token)) token
        (deeper? token) (recur (rest remaining) (inc depth))
        (or (opening? token) (closing? token)) (recur (rest remaining) (dec depth))
        :else (recur (rest remaining) depth)))))

(defn- enclosing-open
  "The bracket opening the collection that holds `token`, which for a
  closing bracket is its partner, or nil at the top level."
  [token-lines token]
  (unmatched (tokens-before token-lines token) opening? closing?))

(defn- matching-close
  "The bracket closing the collection `opener` opens, or nil."
  [token-lines opener]
  (unmatched (tokens-after token-lines opener) closing? opening?))

(declare next-form)

(defn- form-from
  "The tokens of the form that begins at `token`: a collection through its
  closing bracket, a reader mark with the form it marks, or the token
  alone."
  [token-lines token]
  (cond
    (opening? token) (let [close (matching-close token-lines token)]
                       (if close
                         (concat [token] (take-while #(not= (place close) (place %)) (tokens-after token-lines token)) [close])
                         [token]))
    (= :reader (:kind token)) (cons token (next-form token-lines token))
    :else [token]))

(defn- next-form
  "The tokens of the form after `token` in its collection, passing spaces,
  comments, and discarded forms, or nil when the collection closes first."
  [token-lines token]
  (loop [remaining (tokens-after token-lines token)]
    (when-let [candidate (first remaining)]
      (cond
        (contains? passed-kinds (:kind candidate)) (recur (rest remaining))
        (closing? candidate) nil
        (= :discard (:kind candidate)) (when-let [discarded (seq (next-form token-lines candidate))]
                                         (recur (tokens-after token-lines (last discarded))))
        :else (form-from token-lines candidate)))))

(defn- significant [tokens]
  (remove #(contains? passed-kinds (:kind %)) tokens))

(defn- call-head
  "The name at the head of the list `opener` opens, or nil."
  [token-lines opener]
  (when (contains? #{"(" "#("} (:text opener))
    (let [head (first (significant (tokens-after token-lines opener)))]
      (when (name-token? head) head))))

(defn- lit [token style]
  (assoc (select-keys token [:line :index :start :end :kind :text]) :style style))

(defn- partners
  "A bracket and its partner, each lit as :bracket."
  [token-lines token]
  (let [partner (if (closing? token) (enclosing-open token-lines token) (matching-close token-lines token))]
    (map #(lit % :bracket) (remove nil? [token partner]))))

(defn- literal-surroundings
  "A literal drawn stronger, the brackets of the collection holding it lit
  as :enclosing, and the name heading that collection, as the function a
  value is passed to, drawn stronger too."
  [token-lines token]
  (let [open (enclosing-open token-lines token)
        close (when open (matching-close token-lines open))
        head (when open (call-head token-lines open))]
    (concat [(lit token :vivid)]
            (map #(lit % :enclosing) (remove nil? [open close]))
            (when head [(lit head :vivid)]))))

(defn lights
  "What lights up with the inspect key over `position`, each {:line :index
  :start :end :kind :text :style}, the style :gold, :vivid, :bracket, or
  :enclosing. Literals and marks light surroundings only when `lisp?`."
  [token-lines position {:keys [defined? lisp?]}]
  (let [most-lit 400]
    (vec (take most-lit
               (when-let [{:keys [kind text] :as token} (token-at token-lines position)]
                 (cond
                   (name-token? token) [(lit token (if (defined? text) :gold :vivid))]
                   (= :bracket kind) (partners token-lines token)
                   (not lisp?) nil
                   (= :keyword kind) (map #(lit % :vivid) (cons token (significant (next-form token-lines token))))
                   (= :reader kind) (map #(lit % :vivid) (significant (form-from token-lines token)))
                   (contains? literal-kinds kind) (literal-surroundings token-lines token)
                   :else nil))))))
