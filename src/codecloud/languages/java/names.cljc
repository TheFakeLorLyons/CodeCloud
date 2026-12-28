(ns codecloud.languages.java.names
  "The names Java code writes, as Level.draw. A bare draw() is read with the
  type it stands in, and level.draw() with the type level was declared with,
  where the code above says so."
  (:require [clojure.string :as string]))

(def type-words #{"class" "interface" "@interface" "enum" "record"})

(defn java-name
  "nil for a reserved word or anything else."
  [{:keys [kind text]}]
  (when (and (contains? #{:text :definition} kind) (re-find #"^[A-Za-z_$\u00AA-\uFFDC]" text)) text))

(defn type-name?
  "By its case, which packages, methods, and variables never have. URL also
  looks like a constant."
  [written]
  (boolean (re-find #"^[A-Z]" written)))

(defn constant-name? [written]
  (boolean (re-find #"^[A-Z][A-Z0-9_$]+$" written)))

(defn- nested-type? [written]
  (and (type-name? written) (not (constant-name? written))))

(defn java-parts [written]
  (string/split written #"\."))

(defn- short-name
  "As Cell.at for a.b.Level.Cell.at, the shortest code near it writes."
  [written]
  (let [[types members] (split-with nested-type? (drop-while (complement type-name?) (java-parts written)))]
    (if (or (seq types) (seq members))
      (string/join "." (concat (take-last 1 types) members))
      written)))

;; What the code above a name says. Tokens come nearest first.

(defn- mark? [{:keys [kind text]} texts]
  (and (= :bracket kind) (contains? texts text)))

(defn- from-open-bracket
  "The tokens from the nearest bracket still open, or nil."
  [before]
  (loop [remaining before
         closed 0]
    (when-let [token (first remaining)]
      (cond
        (mark? token #{"}" ")" "]"}) (recur (rest remaining) (inc closed))
        (not (mark? token #{"{" "(" "["})) (recur (rest remaining) closed)
        (pos? closed) (recur (rest remaining) (dec closed))
        :else remaining))))

(defn- type-opened
  "The type whose body or record parts `opener` begins, or nil."
  [[opener & above]]
  (let [header (cond->> above
                 (= "{" (:text opener)) (take-while #(not (contains? #{";" "{" "}"} (:text %)))))]
    (when (mark? opener #{"{" "("})
      (some (fn [[named {word :text}]]
              (when (and (= :definition (:kind named)) (contains? type-words word)) (:text named)))
            (take (if (= "(" (:text opener)) 1 (count header)) (partition 2 1 header))))))

(defn- types-around
  "As \"Level.Cell\", or nil."
  [before]
  (loop [from-open (from-open-bracket before)
         types ()]
    (if from-open
      (recur (from-open-bracket (rest from-open)) (if-let [opened (type-opened from-open)] (cons opened types) types))
      (not-empty (string/join "." types)))))

(defn- past-type-arguments
  "Past the <...>, [], and ... that end a type. The tokens as they were when
  a > only compares."
  [before]
  (loop [[{:keys [kind text] :as token} & further :as remaining] before
         depth 0]
    (cond
      (= ">" text) (recur further (inc depth))
      (and (= "<" text) (pos? depth)) (recur further (dec depth))
      (= "..." text) (recur further depth)
      (and (= "]" text) (= "[" (:text (first further)))) (recur (rest further) depth)
      (zero? depth) remaining
      (or (java-name token) (contains? #{:keyword :reader} kind) (contains? #{"," "." "?" "&" "extends" "super"} text)) (recur further depth)
      :else before)))

(defn- names-along
  "As [\"a\" \"b\" \"Level\"], from tokens that begin with them."
  [tokens]
  (loop [[{:keys [text] :as token} joiner & further] tokens
         names []]
    (cond
      (nil? (java-name token)) names
      (= "." (:text joiner)) (recur further (conj names text))
      :else (conj names text))))

(defn- goes-on?
  "new Level.Builder().build() does, from the tokens after its new."
  [made]
  (loop [[{:keys [text] :as token} & further] made
         depth 0
         called? false]
    (cond
      (nil? token) false
      (mark? token #{"(" "[" "{"}) (recur further (inc depth) true)
      (mark? token #{")" "]" "}"}) (recur further (dec depth) called?)
      (or (pos? depth) (not called?)) (recur further depth called?)
      :else (= "." text))))

(defn- declared-type
  "The type before a declared name, :unknown for int or var, or nil when none
  stands there."
  [before after]
  (let [[{:keys [kind text]} :as from-type] (past-type-arguments before)
        [equals maker & made] after
        joined #(not-empty (string/join "." %))]
    (cond
      (= "var" text) (or (when (and (= "=" (:text equals)) (= "new" (:text maker)) (not (goes-on? made))) (joined (names-along made)))
                         :unknown)
      (= :keyword kind) :unknown
      :else (joined (reverse (names-along from-type))))))

(defn- shared-type
  "The type of y in int x = 1, y = 2, from the tokens before it, or nil."
  [before]
  (loop [[{:keys [text] :as token} & further] before
         following nil
         closed 0]
    (cond
      (or (nil? token) (and (zero? closed) (or (= ";" text) (mark? token #{"{" "(" "["})))) nil
      (mark? token #{"}" ")" "]"}) (recur further token (inc closed))
      (mark? token #{"{" "(" "["}) (recur further token (dec closed))
      :else (or (when (and (zero? closed) (java-name token) (contains? #{"=" ","} (:text following))) (declared-type further nil))
                (recur further token closed)))))

(defn- declaration-above
  "{:type :owner} for the nearest declaration in reach, or the nearest
  field, the :owner being the type it is a field of."
  [before wanted field?]
  (loop [remaining before
         after ()
         closed 0
         ;; The parts of a method are in reach from its body, and those of the
         ;; methods above it are not.
         header? true]
    (when-let [{:keys [text] :as token} (first remaining)]
      (let [further (rest remaining)
            following (:text (first after))
            found (when (and (zero? closed) (= wanted text) (not (contains? #{"(" "." "::"} following)))
                    (or (declared-type further after)
                        (when (and (= "," (:text (first further))) (contains? #{"=" "," ";"} following)) (shared-type further))))
            owner (when (and found (some-> (from-open-bracket further) type-opened)) (types-around further))
            after (cons token after)]
        (cond
          (and found (or owner (not field?))) {:type (when-not (= :unknown found) found) :owner owner}
          (mark? token #{"}"}) (recur further after (inc closed) false)
          (mark? token #{")" "]"}) (recur further after (if (and header? (zero? closed)) closed (inc closed)) header?)
          (mark? token #{"{" "(" "["}) (if (pos? closed)
                                         (recur further after (dec closed) header?)
                                         (recur further after closed (or header? (= "{" text))))
          (and (zero? closed) (= ";" text)) (recur further after closed false)
          :else (recur further after closed header?))))))

(defn- reached-through
  "As [\"this\" \"level\"] for draw in this.level.draw, and [\"\"] for draw in
  found().draw."
  [before]
  (loop [[{joiner :text} {:keys [text] :as owner} & further] (past-type-arguments before)
         parts ()]
    (cond
      (not (contains? #{"." "::"} joiner)) (vec parts)
      ;; Level.this.draw is a member of Level.
      (and (contains? #{"this" "super"} text) (contains? #{"." "::"} (:text (first further)))) (recur further parts)
      (or (java-name owner) (contains? #{"this" "super"} text)) (recur further (cons text parts))
      :else (into [""] parts))))

(defn- annotation-around
  "As Found for level in @Found(level = 0), or nil."
  [before]
  (when (contains? #{"(" ","} (:text (first before)))
    (let [[opener {:keys [kind text]}] (from-open-bracket before)]
      (when (and (= "(" (:text opener)) (= :reader kind)) (subs text 1)))))

(defn- in-type [before own-name]
  (if-let [type-name (types-around before)]
    (str type-name "." own-name)
    own-name))

(defn- bare-name
  "A variable keeps its own name, and anything else is a member of the type
  around it. case NORTH leaves out the type it is of."
  [{own-name :text :as token} before {following :text :as after}]
  (let [variable (when-not (or (= "(" following) (type-name? own-name)) (declaration-above (cons token before) own-name false))
        previous (:text (first before))]
    (cond
      (nested-type? own-name) own-name
      ;; URL url and new URL() name a type, where URL alone is a constant.
      (and (type-name? own-name) (or (java-name after) (contains? #{"case" "new"} previous))) own-name
      (:owner variable) (str (:owner variable) "." own-name)
      variable own-name
      :else (in-type before own-name))))

(defn- member-name [own-name before parts]
  (let [holder (peek parts)
        type-of (fn [variable] (:type (declaration-above before variable (= "this" (first parts)))))]
    (cond
      (= ["this"] parts) (in-type before own-name)
      (= ["super"] parts) (str "super." own-name)
      (or (= [holder] parts) (= ["this" holder] parts)) (str (or (when-not (= "" holder) (type-of holder)) holder) "." own-name)
      :else (str holder "." own-name))))

(defn- java-names
  "A type keeps its package and the types around it as what it is reached
  through."
  [{:keys [kind text start] :as token} before [{following :text :as after}]]
  (let [annotation? (= :reader kind)
        parts (if annotation? (pop (java-parts (subs text 1))) (reached-through before))
        own-name (cond
                   annotation? (peek (java-parts (subs text 1)))
                   (and (seq parts) (= "new" text)) text
                   :else (java-name token))
        end (+ start (count text))
        annotation (when (and own-name (= "=" following)) (annotation-around before))
        named (fn [written]
                (let [short (short-name written)]
                  (cond-> {:name short :through (subs written 0 (- (count written) (count short)))
                           :start (- end (count own-name)) :end end}
                    (and (= "=" following) (not annotation)) (assoc :assigned? true))))
        written (cond
                  (nil? own-name) nil
                  annotation (str annotation "." own-name)
                  (or annotation? (some type-name? parts) (and (seq parts) (type-name? own-name))) (string/join "." (conj parts own-name))
                  (seq parts) (member-name own-name before parts)
                  :else (bare-name token before after))
        made? (and written (not= "." following) (= "new" (:text (nth before (* 2 (count parts)) nil))))]
    (cond-> []
      written (conj (named written))
      made? (conj (named (str written ".new"))))))

(defn- java-named?
  "Without an import to settle it. level.draw can be the draw of any type,
  and a variable is none of them."
  [written definition-name]
  (let [[own-name owner] (rseq (java-parts (short-name written)))
        [defined-name defined-in] (rseq (java-parts (short-name definition-name)))]
    (and (= own-name defined-name)
         (cond
           (nil? owner) (type-name? own-name)
           (nested-type? owner) (= owner defined-in)
           :else (some? defined-in)))))

(def naming
  {:in-token java-names
   :reads-back? true
   :parts java-parts
   :named? java-named?
   :used-as short-name})
