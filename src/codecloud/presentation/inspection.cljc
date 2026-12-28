(ns codecloud.presentation.inspection
  "What lights up under the pointer while the inspect key is held. Zero-based."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.languages.names :as names]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.highlight :as highlight]))

(def ^:private literal-kinds #{:number :string :constant})

(def ^:private passed-kinds
  "What stands between forms."
  #{:space :comment})

(def ^:private reach-lines
  "How far a search goes, so a file with unclosed brackets can't stall a frame."
  400)

(defn line-text
  [token-lines line]
  (apply str (map second (get token-lines line))))

(defn character-at-visual
  "The inverse of a screen column with tabs."
  [text visual tab-size]
  (loop [index 0]
    (if (and (< index (count text)) (<= (editing-state/visual-column text (inc index) tab-size) visual))
      (recur (inc index))
      index)))

(defn- located-line [token-lines line]
  (loop [tokens (get token-lines line)
         index 0
         column 0
         located []]
    (if-let [[kind text] (first tokens)]
      (recur (rest tokens) (inc index) (+ column (count text))
             (conj located {:line line :index index :start column :end (+ column (count text)) :kind kind :text text}))
      located)))

(defn token-at [token-lines [line column]]
  (some #(when (and (<= (:start %) column) (< column (:end %))) %) (located-line token-lines line)))

(defn- name-token? [token]
  (contains? highlight/name-kinds (:kind token)))

(defn written-name
  "The name with what it is reached through, as Board::read. found().draw
  gives .draw."
  [token-lines {:keys [line start text]}]
  (let [longest-chain 200
        before (subs (line-text token-lines line) (max 0 (- start longest-chain)) start)
        through (re-find #"(?:[A-Za-z_$][\w$]*(?:\?\.|\.|::|->))*$" before)
        ;; Three dots spread a name, and don't reach it.
        joiner (re-find #"(?:\?\.|(?<!\.\.)\.|::|->)$" (subs before 0 (- (count before) (count through))))]
    (str joiner through text)))

(defn- marked-name
  "cell in class=\"map cell\" gives .cell."
  [token-lines [line :as position] language-id]
  (let [{:keys [name start end through]} (names/name-at language-id token-lines position)]
    (when name
      (assoc (token-at token-lines position)
             :start start
             :end end
             :text (subs (line-text token-lines line) start end)
             :name (str through name)))))

(defn name-at
  "The token at `position` with its written :name, or nil."
  [token-lines position language-id]
  (if (names/marked? language-id)
    (marked-name token-lines position language-id)
    (when-let [token (token-at token-lines position)]
      (when (name-token? token)
        (assoc token :name (if (:qualified-names? (catalog/language language-id))
                             (:text token)
                             (written-name token-lines token)))))))

(defn word-at
  "For a name that the lexer doesn't mark. nil without a letter."
  [token-lines [line column] language-id]
  (let [text (line-text token-lines line)
        [[_ start] [_ end]] (editing-state/word-range {:lines [text]} [0 column] language-id)]
    (re-find #".*[A-Za-z_].*" (subs text start end))))

(defn- place [token]
  [(:line token) (:index token)])

(defn- tokens-after [token-lines {:keys [line index]}]
  (let [last-line (min (dec (count token-lines)) (+ line reach-lines))]
    (concat (drop (inc index) (located-line token-lines line))
            (mapcat #(located-line token-lines %) (range (inc line) (inc last-line))))))

(defn- tokens-before [token-lines {:keys [line index]}]
  (let [first-line (max 0 (- line reach-lines))]
    (concat (reverse (take index (located-line token-lines line)))
            (mapcat #(reverse (located-line token-lines %)) (range (dec line) (dec first-line) -1)))))

(defn- closing? [{:keys [kind text]}]
  (and (= :bracket kind) (contains? highlight/closing-brackets text)))

(defn- opening? [{:keys [kind] :as token}]
  (and (= :bracket kind) (not (closing? token))))

(defn- unmatched
  "The first accepted token with no bracket left open before it."
  [tokens wanted? deeper?]
  (loop [remaining tokens
         depth 0]
    (when-let [token (first remaining)]
      (cond
        (and (zero? depth) (wanted? token)) token
        (deeper? token) (recur (rest remaining) (inc depth))
        (or (opening? token) (closing? token)) (recur (rest remaining) (dec depth))
        :else (recur (rest remaining) depth)))))

(defn- enclosing-open [token-lines token]
  (unmatched (tokens-before token-lines token) opening? closing?))

(defn- matching-close [token-lines opener]
  (unmatched (tokens-after token-lines opener) closing? opening?))

(declare next-form)

(defn- form-from
  "A collection to its closing bracket, a reader mark with its form, or one token."
  [token-lines token]
  (cond
    (opening? token) (let [close (matching-close token-lines token)]
                       (if close
                         (concat [token] (take-while #(not= (place close) (place %)) (tokens-after token-lines token)) [close])
                         [token]))
    (= :reader (:kind token)) (cons token (next-form token-lines token))
    :else [token]))

(defn- next-form [token-lines token]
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

(defn- call-head [token-lines opener]
  (when (contains? #{"(" "#("} (:text opener))
    (let [head (first (significant (tokens-after token-lines opener)))]
      (when (name-token? head) head))))

(defn- lit [token style]
  (assoc (select-keys token [:line :index :start :end :kind :text]) :style style))

(defn- partners [token-lines token]
  (let [partner (if (closing? token) (enclosing-open token-lines token) (matching-close token-lines token))]
    (map #(lit % :bracket) (remove nil? [token partner]))))

(defn- literal-surroundings [token-lines token]
  (let [open (enclosing-open token-lines token)
        close (when open (matching-close token-lines open))
        head (when open (call-head token-lines open))]
    (concat [(lit token :vivid)]
            (map #(lit % :enclosing) (remove nil? [open close]))
            (when head [(lit head :vivid)]))))

(defn lights
  "[{:line :index :start :end :kind :text :style}], :style being :gold,
  :vivid, :bracket, or :enclosing."
  [token-lines position {:keys [defined? language-id]}]
  (let [most-lit 400
        lisp? (:lisp? (catalog/language language-id))
        named (name-at token-lines position language-id)]
    (vec (take most-lit
               (when-let [{:keys [kind] :as token} (or named (token-at token-lines position))]
                 (cond
                   named [(lit named (if (defined? (:name named)) :gold :vivid))]
                   (name-token? token) [(lit token :vivid)]
                   (= :bracket kind) (partners token-lines token)
                   (not lisp?) nil
                   (= :keyword kind) (map #(lit % :vivid) (cons token (significant (next-form token-lines token))))
                   (= :reader kind) (map #(lit % :vivid) (significant (form-from token-lines token)))
                   (contains? literal-kinds kind) (literal-surroundings token-lines token)))))))
