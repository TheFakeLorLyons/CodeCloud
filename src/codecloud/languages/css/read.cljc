(ns codecloud.languages.css.read
  "Reads CSS, SCSS, Sass, and Less for their rules, mixins, functions, and imports."
  (:require [clojure.string :as string]
            [codecloud.languages.css.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure
             :refer [brace-nesting bracket-depths items matching-close measured-entries statement-forms]]))

(def ^:private complection-rules
  {:decisions #{"@if" "@each" "@for" "@while"}})

;; Statements

(defn- interpolation?
  "The bracket of #{...} or @{...} within a name."
  [tokens index]
  (let [previous (get tokens (dec index))
        token (nth tokens index)]
    (boolean (and (= "{" (:text token))
                  previous
                  (re-find #"[#@]$" (:text previous))
                  (= (:line previous) (:line token))
                  (= (:column token) (+ (:column previous) (count (:text previous))))))))

(defn- braced-statements
  "[{:start :end :open :close :parent}] in order, nested ones after the
  rule around them."
  [tokens depths]
  (loop [index 0
         start 0
         open-rules []
         found []]
    (if (>= index (count tokens))
      (cond-> found (< start index) (conj {:start start :end index :parent (peek open-rules)}))
      (let [text (:text (nth tokens index))
            bracket? (= :bracket (:kind (nth tokens index)))
            statement {:start start :end index :parent (peek open-rules)}
            next-found (cond-> found (< start index) (conj statement))]
        (cond
          (and bracket? (or (contains? #{"(" "["} text) (interpolation? tokens index)))
          (recur (inc (matching-close tokens depths index)) start open-rules found)
          (and bracket? (= "{" text))
          (recur (inc index) (inc index) (conj open-rules (count found))
                 (conj found (assoc statement :open index :close (matching-close tokens depths index))))
          (and bracket? (= "}" text))
          (recur (inc index) (inc index) (if (seq open-rules) (pop open-rules) open-rules) next-found)
          (= ";" text) (recur (inc index) (inc index) open-rules next-found)
          :else (recur (inc index) start open-rules found))))))

(defn- indented-statements
  "As braced-statements, for Sass without braces. A line ending in a comma
  or within brackets goes on."
  [tokens depths]
  (let [line-starts (into [0]
                          (filter (fn [index]
                                    (let [previous (nth tokens (dec index))]
                                      (and (> (:line (nth tokens index)) (:line previous))
                                           (zero? (nth depths index))
                                           (not (string/ends-with? (:text previous) ","))))))
                          (range 1 (count tokens)))
        lines (if (empty? tokens) [] (mapv vector line-starts (conj (subvec line-starts 1) (count tokens))))
        indent-of (fn [[start _end]] (:column (nth tokens start)))]
    (loop [position 0
           open-rules []
           found []]
      (if-let [[start end :as line] (get lines position)]
        (let [indent (indent-of line)
              enclosing (into [] (take-while #(< (indent-of (nth lines %)) indent)) open-rules)
              block-lines (count (take-while #(> (indent-of %) indent) (subvec lines (inc position))))]
          (recur (inc position)
                 (conj enclosing position)
                 (conj found (cond-> {:start start :end end :parent (peek enclosing)}
                               (pos? block-lines) (assoc :open (dec end)
                                                         :close (dec (second (nth lines (+ position block-lines)))))))))
        found))))

;; Definitions

(defn- head-text
  "The text without breaks and comments, and each character's line."
  [tokens {:keys [start end]}]
  (loop [index start
         text ""
         lines []]
    (if (>= index end)
      {:text text :lines lines}
      (let [token (nth tokens index)
            previous (when (> index start) (nth tokens (dec index)))
            gap (if (and previous
                         (or (not= (:line previous) (:line token))
                             (not= (:column token) (+ (:column previous) (count (:text previous))))))
                  " "
                  "")
            added (str gap (:text token))]
        (recur (inc index) (str text added) (into lines (repeat (count added) (:line token))))))))

(defn- without-arguments
  "Blanks what is in brackets, as in :not(.wide), and names cut short by an
  interpolation."
  [selector]
  (let [blank (fn [found] (apply str (repeat (count (if (string? found) found (first found))) " ")))
        without-innermost (fn [text] (string/replace text #"\([^()]*\)|\[[^\[\]]*\]" blank))]
    (-> (string/replace selector #"[.#%&]?[\w-]*[#@]\{[^{}]*\}[\w-]*" blank)
        without-innermost
        without-innermost)))

(def ^:private marked-name #"[.#%][A-Za-z_-][\w-]*")

(defn- names-at
  "[[name position]]."
  [pattern text]
  (loop [from 0
         found []]
    (if-let [matched (re-find pattern (subs text from))]
      (let [at (+ from (string/index-of (subs text from) matched))]
        (recur (+ at (count matched)) (conj found [matched at])))
      found)))

(defn- selector-parts
  "{:subjects :mentions}: the names a rule styles, and those it only
  passes, as .map in .map .cell. &--wall adds to each of `parents`."
  [text parents]
  (let [plain (without-arguments text)
        last-compound (fn [start end]
                        (let [selector (string/trimr (subs plain start end))
                              compound (re-find #"[^\s>+~]*$" selector)]
                          [compound (+ start (- (count selector) (count compound)))]))
        commas (keep-indexed (fn [position character] (when (= "," (str character)) position)) plain)
        compounds (map last-compound (cons 0 (map inc commas)) (concat commas [(count plain)]))
        subjects (vec (for [[compound start] compounds
                            [subject position] (concat (names-at marked-name compound)
                                                       (when-let [suffix (second (re-find #"^&([\w-]+)" compound))]
                                                         (map (fn [parent] [(str parent suffix) 0]) parents)))]
                        [subject (+ start position)]))]
    {:subjects subjects
     :mentions (names-at marked-name plain)}))

(defn- defined-by
  "[[name kind position]], or nil for a selector and for a head that names nothing."
  [text {:keys [block? top?]}]
  (let [named (fn [pattern kind & [mark]]
                (when-let [[_ found] (re-find pattern text)]
                  [[(str mark found) kind 0]]))]
    (or (named #"^@(?:mixin|function)\s+([\w-]+)" :function)
        (when block? (named #"^=\s*([\w-]+)" :function))
        (when block? (named #"^@(?:-[a-z]+-)?keyframes\s+[\"']?([\w-]+)" :value))
        (when block? (named #"^([.#][\w-]+)\s*\(.*\)\s*(?:when\b.*)?$" :function))
        (named #"^@property\s+(--[\w-]+)" :value)
        (named #"^(--[\w-]+)\s*:" :value)
        (when top? (named #"^([$@][\w-]+)\s*:" :value)))))

(defn- sheet-entries
  "Each name where it is first given. Classes, ids, and placeholders are :selector."
  [tokens depths statements]
  (let [entry (fn [{:keys [open close end]} line [found kind]]
                (cond-> {:name found
                         :kind kind
                         :private? false
                         :line line
                         :end-line (:line (nth tokens (or close (dec end))))}
                  (and open (= :function kind))
                  (assoc :measure {:start (inc open) :end close :nesting (brace-nesting tokens depths open close)})))]
    (loop [index 0
           styled [] ; what & stands for in each statement's block
           found []
           mentioned []]
      (if-let [{:keys [start open parent] :as statement} (get statements index)]
        (let [{:keys [text lines]} (if (or open (re-find #"^(?:[$@]|--)" (:text (nth tokens start))))
                                     (head-text tokens statement)
                                     {:text "" :lines []})
              parents (if parent (nth styled parent) [])
              block? (some? open)
              defined (defined-by text {:block? block? :top? (nil? parent)})
              selector? (and block? (nil? defined) (not (re-find #"^[@+]|:$" text)))
              {:keys [subjects mentions]} (when selector? (selector-parts text parents))
              line-of (fn [position] (get lines position (:line (nth tokens start))))
              entries-at (fn [names] (mapv (fn [[named position]] (entry statement (line-of position) [named :selector])) names))]
          (recur (inc index)
                 (conj styled (if selector? (or (seq (map first subjects)) []) parents))
                 (into found (if defined (map #(entry statement (line-of 0) %) defined) (entries-at subjects)))
                 (into mentioned (entries-at mentions))))
        (sort-by :line (structure/first-of-each-name (into found mentioned)))))))

(defn style-sheet-structure
  "`indented?` for Sass without braces."
  [indented? tokens text-lines measuring]
  (let [depths (bracket-depths tokens)
        statements (if indented? (indented-statements tokens depths) (braced-statements tokens depths))
        entries (vec (sheet-entries tokens depths statements))
        definitions (mapv #(dissoc % :measure) entries)
        statement-ranges (if indented?
                           (into [] (comp (remove :parent) (map (fn [{:keys [start end close]}] [start (if close (inc close) end)])))
                                 statements)
                           (items tokens depths))]
    {:definitions definitions
     :top-level-forms (statement-forms tokens text-lines [] (fn [start _end] start) statement-ranges)
     :measured (measured-entries complection-rules tokens measuring entries)
     :facts (structure/name-facts :css tokens definitions)}))


;; Imports

(defn- url-argument
  "[address end]."
  [tokens index]
  (let [closing (some #(when (= ")" (:text (nth tokens %))) %) (range (+ 2 index) (count tokens)))
        inside (when closing (subvec tokens (+ 2 index) closing))]
    (when closing
      [(if (and (= 1 (count inside)) (= :string (:kind (first inside))))
         (scanner/unquoted (:text (first inside)))
         (apply str (map :text inside)))
       (inc closing)])))

(defn- rule-addresses
  "Sass allows several."
  [tokens index first-only?]
  (loop [position (inc index)
         found []]
    (let [{:keys [kind text] :as token} (scanner/token-at tokens position)]
      (cond
        (or (nil? token) (= ";" text) (and first-only? (seq found))) found
        (= :string kind) (recur (inc position) (conj found (scanner/unquoted text)))
        (= "," text) (recur (inc position) found)
        (and (= "url" text) (= "(" (:text (scanner/token-at tokens (inc position)))))
        (if-let [[address end] (url-argument tokens position)]
          (recur end (conj found address))
          found)
        (and (= "(" text) (empty? found))
        (recur (or (some #(when (= ")" (:text (nth tokens %))) (inc %)) (range position (count tokens)))
                   (count tokens))
               found)
        :else found))))

(defn- namespace-of
  "As tokens for @use \"abstracts/tokens\", * when it needs none."
  [tokens index address]
  (let [rule (take-while #(not= ";" (:text %)) (subvec tokens index (min (count tokens) (+ 5 index))))
        [_as given] (drop-while #(not= "as" (:text %)) rule)]
    (or (:text given)
        (second (re-find #"([^/:]+?)(?:\.\w+)?$" address)))))

(defn- imports
  "Every name comes with @import and @forward. @use reaches them through a namespace."
  [tokens]
  (into []
        (comp (keep-indexed (fn [index {:keys [kind text line]}]
                              (when (= :special kind)
                                (case (string/lower-case text)
                                  "@import" [index line false]
                                  ("@use" "@forward") [index line true]
                                  nil))))
              (mapcat (fn [[index line first-only?]]
                        (for [address (rule-addresses tokens index first-only?)
                              :let [namespace-name (when (= "@use" (string/lower-case (:text (nth tokens index))))
                                                     (namespace-of tokens index address))
                                    through? (and namespace-name (not= "*" namespace-name))]]
                          {:specifier address :kind :import :resolver :css :brings-all? (not through?) :line line
                           :reaches-names? through?
                           :binds (if through? [{:local namespace-name :name nil :uses {}}] [])}))))
        tokens))

(defn- read-style-sheet [path text options]
  (structure/read-structured :css path text options
                             (comp imports scanner/significant)
                             (partial style-sheet-structure (string/ends-with? (string/lower-case path) ".sass"))))

(def adapter {:read read-style-sheet :resolvers resolve/resolvers})
