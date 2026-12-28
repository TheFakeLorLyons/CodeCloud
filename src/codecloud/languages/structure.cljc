(ns codecloud.languages.structure
  "What adapters built on tokens share: definitions, top-level forms, and
  complection. Nesting counts as in Clojure, so scores compare across
  languages."
  (:require [clojure.string :as string]
            [codecloud.languages.names :as names]
            [codecloud.languages.page-docs :as page-docs]
            [codecloud.languages.plain :as plain]
            [codecloud.languages.scanner :as scanner]
            [codecloud.model.complection :as complection]
            [codecloud.model.source :as source]))

;; Tokens

(defn- punctuation? [text]
  (boolean (re-matches #"[^\w\s\"'`$]+" text)))

(defn merged-operators
  "Joins adjacent punctuation, as =>, &&, or ?.."
  [tokens]
  (reduce (fn [merged {:keys [kind text line column] :as token}]
            (let [previous (peek merged)]
              (if (and previous
                       (= :text kind (:kind previous))
                       (not (:continues? token))
                       (punctuation? text)
                       (punctuation? (:text previous))
                       (= line (:line previous))
                       (= column (+ (:column previous) (count (:text previous)))))
                (conj (pop merged) (assoc previous :text (str (:text previous) text)))
                (conj merged token))))
          []
          tokens))

(defn opening? [{:keys [kind text]}]
  (and (= :bracket kind) (contains? #{"(" "[" "{"} text)))

(defn closing? [{:keys [kind text]}]
  (and (= :bracket kind) (contains? #{")" "]" "}"} text)))

(defn nesting-depths
  "A closer has the depth of its opener."
  [opener? closer? tokens]
  (first (reduce (fn [[levels depth] token]
                   (let [here (if (closer? token) (max 0 (dec depth)) depth)]
                     [(conj levels here) (if (opener? token) (inc here) here)]))
                 [[] 0]
                 tokens)))

(defn bracket-depths [tokens]
  (nesting-depths opening? closing? tokens))

(defn matching-close
  "The last index when it never closes."
  [tokens depths open-index]
  (let [depth (nth depths open-index)]
    (or (some #(when (and (closing? (nth tokens %)) (= depth (nth depths %))) %)
              (range (inc open-index) (count tokens)))
        (dec (count tokens)))))

;; Brackets and their partners, as `laid-out` finds them once for a file.

(defn laid-out
  "{:tokens :depths :closes}, with {open-index close-index}."
  [tokens]
  {:tokens tokens
   :depths (bracket-depths tokens)
   :closes (loop [index 0
                  open ()
                  closes (transient {})]
             (if (= index (count tokens))
               (persistent! closes)
               (let [token (nth tokens index)]
                 (cond
                   (opening? token) (recur (inc index) (cons index open) closes)
                   (and (closing? token) (seq open)) (recur (inc index) (rest open) (assoc! closes (first open) index))
                   :else (recur (inc index) open closes)))))})

(defn text-at [{:keys [tokens]} index]
  (:text (get tokens index)))

(defn mark?
  "Not when it is part of a string."
  [{:keys [tokens]} index texts]
  (let [{:keys [kind text]} (get tokens index)]
    (and (not= :string kind) (contains? texts text))))

(defn partner
  "The end when it never closes."
  [{:keys [tokens closes]} open]
  (get closes open (count tokens)))

(defn stop-at
  "The first of `texts` outside brackets, or `end`."
  [{:keys [tokens] :as layout} start end texts]
  (loop [index start]
    (cond
      (>= index end) end
      (mark? layout index texts) index
      (opening? (nth tokens index)) (recur (inc (partner layout index)))
      :else (recur (inc index)))))

;; Names

(defn name-like? [token]
  (and token
       (contains? #{:text :definition :constant :keyword} (:kind token))
       (re-matches #"[A-Za-z_$][\w$]*" (:text token))))

(defn- chain-at
  "[dotted-name end], as np.hanning, or nil."
  [tokens index]
  (when (and (name-like? (get tokens index))
             (not (contains? #{"." "?."} (:text (get tokens (dec index))))))
    (loop [end (inc index)
           parts [(:text (get tokens index))]]
      (if (and (= "." (:text (get tokens end))) (name-like? (get tokens (inc end))))
        (recur (+ 2 end) (conj parts (:text (get tokens (inc end)))))
        [(string/join "." parts) end]))))

(defn chains
  "[{:name :index :called?}]."
  [tokens start end]
  (loop [index start
         found []]
    (if (>= index end)
      found
      (if-let [[dotted chain-end] (chain-at tokens index)]
        (recur chain-end (conj found {:name dotted :index index :called? (= "(" (:text (get tokens chain-end)))}))
        (recur (inc index) found)))))

(defn first-of-each-name [entries]
  (first (reduce (fn [[kept names-kept] {entry-name :name :as entry}]
                   (if (contains? names-kept entry-name)
                     [kept names-kept]
                     [(conj kept entry) (conj names-kept entry-name)]))
                 [[] #{}]
                 entries)))

;; Measuring a definition

;; A language's `complection-rules` hold any of :decisions,
;; :decision-operators, :decision-directives, :asynchronous-words,
;; :asynchronous-operators, :asynchronous-calls, :state-words, and
;; :state-calls.

(defn- last-segment [dotted]
  (if-let [dot-index (string/last-index-of dotted ".")]
    (subs dotted (inc dot-index))
    dotted))

(defn- chains-between [name-chains start end]
  (let [first-from (fn [index]
                     (loop [low 0
                            high (count name-chains)]
                       (if (< low high)
                         (let [middle (quot (+ low high) 2)]
                           (if (< (:index (nth name-chains middle)) index)
                             (recur (inc middle) high)
                             (recur low middle)))
                         low)))]
    (subvec name-chains (first-from start) (first-from end))))

(defn- word-count
  "Leaves out members, as .catch, but not Rust's .await, which its lexer
  reads as reserved."
  [tokens start end words operators]
  (count (filter (fn [index]
                   (let [{:keys [kind text]} (nth tokens index)]
                     (or (and (contains? words text)
                              (contains? #{:special :keyword :text :constant} kind)
                              (or (= :special kind) (not= "." (:text (get tokens (dec index))))))
                         (and (= :text kind) (contains? operators text)))))
                 (range start end))))

(defn- decision-count [{:keys [decisions decision-operators decision-directives]} tokens start end]
  (count (filter (fn [index]
                   (let [{:keys [kind text]} (nth tokens index)]
                     (or (and (= :special kind) (contains? decisions text))
                         (and (= :text kind) (contains? decision-operators text))
                         (and (= :reader kind) (contains? decision-directives (string/replace text #"\s+" ""))))))
                 (range start end))))

(defn- symbol-flag-counts
  "By the whole chain or its last name."
  [compiled-flags name-chains]
  (if (empty? (:by-name compiled-flags))
    {}
    (reduce (fn [found {dotted :name}]
              (reduce (fn [counts flag-name] (update counts flag-name (fnil inc 0)))
                      found
                      (distinct (concat (get-in compiled-flags [:by-name dotted])
                                        (get-in compiled-flags [:by-name (last-segment dotted)])))))
            {}
            name-chains)))

(defn measure-span
  "Shaped like complection/measure's."
  [complection-rules tokens start end nesting {:keys [compiled-flags text-lines] file-chains :name-chains} line end-line]
  (let [name-chains (chains-between file-chains start end)
        called (filter :called? name-chains)
        call-count (fn [names] (count (filter #(or (contains? names (:name %)) (contains? names (last-segment (:name %))))
                                              called)))]
    {:lines (inc (- end-line line))
     :branches (decision-count complection-rules tokens start end)
     :nesting nesting
     :asynchronous (+ (word-count tokens start end (:asynchronous-words complection-rules) (:asynchronous-operators complection-rules))
                      (call-count (:asynchronous-calls complection-rules)))
     :state (+ (word-count tokens start end (:state-words complection-rules) #{})
               (call-count (:state-calls complection-rules)))
     :flags (merge-with + (symbol-flag-counts compiled-flags name-chains)
                        (complection/text-flags compiled-flags (complection/span-text text-lines line end-line)))}))

(defn measured-entries
  "Pairs each entry with what is measured of its :measure span."
  [complection-rules tokens measuring entries]
  (for [{:keys [measure line end-line] :as entry} entries
        :when measure]
    [entry (measure-span complection-rules tokens (:start measure) (:end measure) (:nesting measure)
                         measuring line end-line)]))

(defn- measured-form
  "nil when it scores zero."
  [measurements thresholds {definition-name :name :keys [line end-line]}]
  (let [score (complection/score measurements thresholds)]
    (when (pos? score)
      {:name definition-name
       :line line
       :end-line end-line
       :score (complection/rounded score)
       :excesses (complection/excesses measurements thresholds)})))

(defn form-span [text-lines line end-line head form-name]
  {:line line
   :column 1
   :end-line end-line
   :end-column (inc (count (nth text-lines (dec end-line) "")))
   :head head
   :name form-name})

(defn statement-forms
  "`head-index` takes a statement's start and end, and returns the token
  that heads it."
  [tokens text-lines entries head-index statement-ranges]
  (mapv (fn [[start end]]
          (let [line (:line (nth tokens start))]
            (form-span text-lines line (:line (nth tokens (dec end)))
                       (:text (nth tokens (head-index start end)))
                       (some #(when (= line (:line %)) (:name %)) entries))))
        statement-ranges))

;; Statements

(defn head-index
  "Past async, export, default, and declare."
  [tokens start end]
  (loop [index start]
    (if (and (< (inc index) end)
             (contains? #{"async" "export" "default" "declare" "abstract"} (:text (nth tokens index))))
      (recur (inc index))
      index)))

(defn body-start
  "After the colon that ends a compound statement's header."
  [tokens depths {:keys [start end]}]
  (let [depth (nth depths start)]
    (or (some #(when (and (= ":" (:text (nth tokens %))) (= depth (nth depths %))) (inc %))
              (range start end))
        end)))

;; Braced bodies, as scripts and style sheets have

(def ^:private continuing-operators
  "They carry a statement over a line's end."
  #{"=" "," "." "?." "=>" "+" "-" "*" "/" "%" "**" "&&" "||" "??" "?" ":" "|" "&" "<" ">" "==" "===" "!="
    "!==" "<=" ">=" "+=" "-=" "*=" "/=" "&&=" "||=" "??="})

(def ^:private statement-words
  #{"abstract" "class" "const" "declare" "enum" "export" "function" "import" "interface" "let" "namespace" "type" "var"})

(defn starts-anew?
  "A { on its own line goes on with the statement above. A > at a line's
  end may close type arguments, as in Map<string, number>."
  [{previous-text :text :as previous} {:keys [text] :as token}]
  (and (> (:line token) (:line previous))
       (or (not (contains? continuing-operators previous-text))
           (and (= ">" previous-text) (contains? statement-words text)))
       (not (and (= :text (:kind previous)) (string/ends-with? previous-text ",")))
       (not (opening? previous))
       (not (contains? continuing-operators text))
       (not= "{" text)
       (not (and (= :text (:kind token)) (string/starts-with? text ">")))
       (not (closing? token))))

(defn- item-break? [tokens depths index]
  (let [token (nth tokens index)
        previous (nth tokens (dec index))]
    (and (zero? (nth depths index))
         (not (:continues? token))
         (or (and (= ";" (:text previous)) (zero? (nth depths (dec index))))
             (and (starts-anew? previous token)
                  (not (contains? #{"else" "catch" "finally" "while" "extends" "implements"} (:text token))))))))

(defn items
  "[[start end]] for a brace language."
  [tokens depths]
  (if (empty? tokens)
    []
    (loop [index 1
           start 0
           found []]
      (cond
        (>= index (count tokens)) (conj found [start (count tokens)])
        (item-break? tokens depths index) (recur (inc index) index (conj found [start index]))
        :else (recur (inc index) start found)))))

(defn ranges-between [start end break?]
  (if (>= start end)
    []
    (let [starts (into [start] (filter break?) (range (inc start) end))]
      (mapv vector starts (conj (subvec starts 1) end)))))

(defn first-index [tokens start end found?]
  (some #(when (found? (nth tokens %)) %) (range start (min end (count tokens)))))

(defn brace-nesting
  "Counts parentheses and braces."
  [tokens depths open-index close-index]
  (let [base (nth depths open-index)]
    (reduce max 0 (keep #(let [{:keys [kind text]} (nth tokens %)]
                           (when (and (= :bracket kind) (contains? #{"(" "{"} text))
                             (- (nth depths %) base)))
                        (range (inc open-index) close-index)))))

;; Reading a file

(defn- imports-with-uses
  "Each bind's :uses, {member count}, nil for the bare name. A bind that
  comes with its uses keeps them."
  [tokens name-chains imports]
  (let [import-lines (into #{} (mapcat (fn [{:keys [line end-line]}]
                                         (when line (range line (inc (or end-line line))))))
                           imports)
        chain-counts (frequencies (keep #(when-not (contains? import-lines (:line (nth tokens (:index %)))) (:name %))
                                        name-chains))
        uses-of (fn [local]
                  (let [prefix (str local ".")]
                    (reduce-kv (fn [tally chain-name use-count]
                                 (cond
                                   (= chain-name local) (update tally nil (fnil + 0) use-count)
                                   (string/starts-with? chain-name prefix)
                                   (update tally (first (string/split (subs chain-name (count prefix)) #"\."))
                                           (fnil + 0) use-count)
                                   :else tally))
                               {}
                               chain-counts)))]
    (mapv (fn [file-import]
            (update file-import :binds (fn [binds]
                                         (mapv #(if (or (:passed-on? %) (:uses %)) % (assoc % :uses (uses-of (:local %)))) binds))))
          imports)))

(defn- assigned?
  "Setting a name doesn't use it."
  [tokens {:keys [index]}]
  (let [after (loop [position (inc index)]
                (if (and (= "." (:text (get tokens position))) (name-like? (get tokens (inc position))))
                  (recur (+ 2 position))
                  position))]
    (= "=" (:text (get tokens after)))))

(defn- local-uses
  "Outside the definitions' names and assignments to them."
  [tokens name-chains definitions]
  (let [own-names (into #{} (comp (map :name) (remove #(string/includes? % "."))) definitions)]
    (frequencies (keep (fn [{chain-name :name index :index :as chain}]
                         (let [first-name (first (string/split chain-name #"\."))]
                           (when (and (contains? own-names first-name)
                                      (not= :definition (:kind (nth tokens index)))
                                      (not (assigned? tokens chain)))
                             first-name)))
                       name-chains))))

(defn name-facts
  "For a language whose names codecloud.languages.names reads. `counted?`
  picks the names to count, and one `shared?` accepts is left to other
  files though this one defines it."
  ([language-id tokens definitions] (name-facts language-id tokens definitions {}))
  ([language-id tokens definitions {:keys [counted? shared?] :or {counted? (complement :assigned?) shared? (constantly false)}}]
   (let [defined-on (into {} (map (juxt :name :line)) (rseq (vec definitions)))
         used (into []
                    (comp (partition-by :line)
                          (mapcat (fn [line-tokens]
                                    (for [{used-name :name :as found}
                                          (names/names-in language-id (mapv #(assoc % :start (dec (:column %))) line-tokens))
                                          :when (counted? found)]
                                      [used-name (:line (first line-tokens))]))))
                    tokens)
         own? (fn [[used-name]] (and (contains? defined-on used-name) (not (shared? used-name))))]
     {:local-references (frequencies (keep (fn [[used-name line]]
                                             (when (not= line (get defined-on used-name line)) used-name))
                                           used))
      :identifier-counts (frequencies (map first (remove own? used)))})))

(defn read-structured
  "Facts of a file read by its tokens. The options an adapter may add:

  :dead-lines     lines that count as no code, as those of an #if 0
  :joined-tokens  replaces `merged-operators` when the lexer already reads
                  operators whole
  :chains-in      replaces `chains` when names hold dots, as R's read.csv
  :doc-rules      for codecloud.languages.page-docs"
  [language-id path text {:keys [flags complection dead-lines joined-tokens chains-in doc-rules]} find-imports find-structure]
  (let [normalized-text (source/normalize-text text)
        text-lines (source/split-lines normalized-text)
        all-tokens (cond->> (scanner/token-stream language-id text-lines)
                     (seq dead-lines) (into [] (remove #(contains? dead-lines (:line %)))))
        merged ((or joined-tokens merged-operators) (scanner/significant all-tokens))
        name-chains (if chains-in (chains-in merged) (chains merged 0 (count merged)))
        compiled-flags (complection/compile-flags flags)
        thresholds (complection/thresholds-with complection)
        {:keys [definitions top-level-forms measured] :as structure} (find-structure merged text-lines
                                                                                     {:compiled-flags compiled-flags
                                                                                      :text-lines text-lines
                                                                                      :name-chains name-chains})
        imports (find-imports all-tokens)]
    (-> (plain/base-facts language-id path normalized-text text-lines {:flags flags})
        (merge (:facts structure))
        (assoc :definitions (vec definitions)
               :top-level-forms (vec top-level-forms)
               :measured-forms (->> measured
                                    (keep (fn [[entry measurements]] (measured-form measurements thresholds entry)))
                                    (sort-by :line)
                                    vec)
               :imports (if (some (comp seq :binds) imports)
                          (imports-with-uses merged name-chains imports)
                          imports)
               :doc (or (:doc (:facts structure)) (page-docs/page-doc doc-rules all-tokens definitions))
               :local-references (or (:local-references (:facts structure)) (local-uses merged name-chains definitions)))
        (update :flag-counts #(merge-with + % (symbol-flag-counts compiled-flags name-chains))))))
