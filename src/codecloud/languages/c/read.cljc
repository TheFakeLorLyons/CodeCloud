(ns codecloud.languages.c.read
  "Reads C and C++. tree-sitter says what is defined where, the braces
  where bodies end, and the tokens what modules a file declares."
  (:require [clojure.string :as string]
            [codecloud.languages.c.link :as link]
            [codecloud.languages.c.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure]
            [codecloud.model.source :as source]))

(def ^:private complection-rules
  ;; Conditionals inside a body decide what code exists, and locks and atomics
  ;; change shared state.
  {:decisions #{"if" "for" "while" "case" "catch"}
   :decision-operators #{"?"}
   :decision-directives #{"#if" "#ifdef" "#ifndef" "#elif" "#elifdef" "#elifndef"}
   :asynchronous-words #{"co_await" "co_yield" "co_return" "thread" "jthread"}
   :asynchronous-calls #{"async" "pthread_create" "thrd_create" "detach"}
   :state-words #{"static" "volatile" "mutable" "thread_local" "const_cast"}
   :state-calls #{"lock" "unlock" "store" "exchange" "fetch_add" "fetch_sub"
                  "compare_exchange_weak" "compare_exchange_strong"}})

;; Queries for tree-sitter. A capture whose name ends in name carries its
;; node's text.

(def ^:private shared-patterns
  "Queries both grammars answer. A macro call may stand in for a function's
  signature."
  ["(function_definition body: (_) @function.body) @function"
   "(function_definition !type declarator: (function_declarator) @function.call.name) @function.untyped"
   "(function_definition (storage_class_specifier) @function.storage.name) @function.stored"
   "(struct_specifier name: (_) @type.name body: (_) @type.body) @type"
   "(union_specifier name: (_) @type.name body: (_) @type.body) @type"
   "(enum_specifier name: (_) @type.name body: (_)) @type"
   "(type_definition declarator: (type_identifier) @type.name) @type"
   "(preproc_function_def name: (identifier) @macro.name) @macro"
   "(preproc_def name: (identifier) @value.name value: (_)) @value"
   "(translation_unit (declaration declarator: (init_declarator declarator: (_) @value.name)) @value)"
   "(translation_unit (_) @form)"])

(def ^:private c-patterns
  ["(function_declarator declarator: (identifier) @function.name)"])

(def ^:private cpp-patterns
  ["(function_declarator declarator: [(identifier) (field_identifier) (qualified_identifier) (destructor_name) (operator_name) (template_function)] @function.name)"
   "(function_definition declarator: [(operator_cast) (qualified_identifier name: (operator_cast))] @function.name)"
   "(class_specifier name: (_) @type.name body: (_) @type.body) @type"
   "(alias_declaration name: (type_identifier) @type.name) @type"
   "(concept_definition name: (identifier) @type.name) @type"
   "(namespace_definition !name body: (_) @unnamed.namespace)"
   "(declaration_list (declaration declarator: (init_declarator declarator: (_) @value.name)) @value)"
   "(declaration_list (_) @form)"])

(def ^:private queries
  "By grammar id."
  {:c (string/join "\n" (concat shared-patterns c-patterns))
   :cpp (string/join "\n" (concat shared-patterns cpp-patterns))})

;; Choosing C or C++

(def ^:private cpp-words
  "One of these makes a header C++."
  #{"namespace" "template" "typename" "virtual" "constexpr" "nullptr" "noexcept" "decltype" "explicit"})

(defn- cpp-code? [tokens]
  (let [merged (structure/merged-operators tokens)]
    (boolean
     (some (fn [index]
             (let [{:keys [kind text]} (nth merged index)
                   following (:text (get merged (inc index)))
                   after-following (:text (get merged (+ 2 index)))]
               (or (= "::" text)
                   (and (contains? #{:special :constant} kind) (contains? cpp-words text))
                   (and (= "class" text) (contains? #{"{" ":" "final"} after-following))
                   (and (contains? #{"public" "private" "protected"} text) (= ":" following)))))
           (range (count merged))))))

(def ^:private cpp-marks
  "Text to look for before lexing a header to settle its language."
  (re-pattern (str "::|\\b(?:"
                   (string/join "|" (sort (into cpp-words ["class" "public" "private" "protected"])))
                   ")\\b")))

(defn file-language
  "A .h file is C++ when its code is."
  [language-id path text-lines]
  (if (and (= :c language-id)
           (= "h" (source/file-extension path))
           (some #(re-find cpp-marks %) text-lines)
           (cpp-code? (scanner/significant (scanner/token-stream :cpp text-lines))))
    :cpp
    language-id))

;; Includes and the names a file uses

(defn includes [tokens]
  (into []
        (keep (fn [index]
                (let [{:keys [kind text line]} (nth tokens index)
                      {header :text header-kind :kind} (scanner/token-at tokens (inc index))]
                  (when (and (= :reader kind)
                             (re-matches #"#\s*(?:include_next|include|import)" text)
                             (= :string header-kind)
                             (>= (count header) 2))
                    {:specifier (subs header 1 (dec (count header)))
                     :kind :include
                     :resolver :c-include
                     :system? (string/starts-with? header "<")
                     :brings-all? true
                     :line line
                     :binds []}))))
        (range (count tokens))))

(def ^:private name-starts
  "Characters a name can begin with."
  (set (map str "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_")))

(defn- identifier-counts
  "{name count}, to match against what included headers define."
  [tokens]
  (frequencies (keep (fn [{:keys [kind text]}]
                       (when (and (contains? #{:text :definition} kind) (contains? name-starts (subs text 0 1)))
                         text))
                     tokens)))

;; Positions, each one number so they compare fast

(defn- position
  "One number that orders positions as the text does. Longer lines are
  minified files, which are left out."
  [line column]
  (let [columns-per-line 10000000]
    (+ (* line columns-per-line) column)))

(defn- start-of [{:keys [line column]}]
  (position line column))

(defn- last-line
  "Preprocessor nodes take in the newline after them, which doesn't count."
  [{:keys [line end-line end-column]}]
  (if (and (= 1 end-column) (> end-line line)) (dec end-line) end-line))

;; Braces among the tokens

(defn- brace-closes
  "{open-index close-index}."
  [tokens]
  (loop [index 0
         open-indexes ()
         closes (transient {})]
    (if (>= index (count tokens))
      (persistent! closes)
      (let [{:keys [kind text]} (nth tokens index)]
        (cond
          (not= :bracket kind) (recur (inc index) open-indexes closes)
          (= "{" text) (recur (inc index) (conj open-indexes index) closes)
          (and (= "}" text) (seq open-indexes)) (recur (inc index) (rest open-indexes)
                                                       (assoc! closes (first open-indexes) index))
          :else (recur (inc index) open-indexes closes))))))

(defn- token-layout [tokens]
  {:tokens tokens
   :positions (mapv start-of tokens)
   :depths (structure/bracket-depths tokens)
   :closes (brace-closes tokens)
   :directive-lines (into #{}
                          (keep #(when (and (= :reader (:kind %)) (string/starts-with? (:text %) "#")) (:line %)))
                          tokens)})

(defn- index-at [positions wanted-position]
  (loop [low 0
         high (count positions)]
    (if (< low high)
      (let [middle (quot (+ low high) 2)]
        (if (< (nth positions middle) wanted-position)
          (recur (inc middle) high)
          (recur low middle)))
      low)))

(defn- brace-block
  "[open close], or nil when no brace starts there."
  [{:keys [tokens positions closes]} capture]
  (let [start (start-of capture)
        index (index-at positions start)]
    (when (and (< index (count positions))
               (= start (nth positions index))
               (= "{" (:text (nth tokens index))))
      (when-let [close (get closes index)]
        [index close]))))

(defn- brace-extent [layout capture]
  (when-let [[open close] (brace-block layout capture)]
    {:start (nth (:positions layout) open)
     :end (nth (:positions layout) close)}))

(defn- enclosing [extents wanted-position]
  (last (filter #(< (:start %) wanted-position (:end %)) extents)))

(defn- declaration-end?
  "A declaration can begin after it. >; closes a template argument list."
  [{:keys [text]}]
  (or (contains? #{"{" "}" ":"} text) (string/ends-with? text ";")))

(defn- declaration-line
  "A template line or a return type above the name belongs to it."
  [{:keys [tokens directive-lines]} name-index]
  (let [after-end (loop [index (dec name-index)]
                    (cond
                      (neg? index) 0
                      (declaration-end? (nth tokens index)) (inc index)
                      :else (recur (dec index))))
        first-code (loop [index after-end]
                     (if (and (< index name-index) (contains? directive-lines (:line (nth tokens index))))
                       (recur (inc index))
                       index))]
    (:line (nth tokens first-code))))

;; Names

(defn- word-at? [text index word]
  (let [word-character? (fn [character] (boolean (and character (re-matches #"[A-Za-z0-9_]" (str character)))))]
    (and (not (word-character? (get text (dec index))))
         (not (word-character? (get text (+ index (count word))))))))

(defn- operator-start [text]
  (loop [from 0]
    (when-let [index (string/index-of text "operator" from)]
      (if (word-at? text index "operator") index (recur (inc index))))))

(defn- without-template-arguments
  "Ring<T> reads Ring, but operator<< stays whole."
  [text]
  (let [cut (or (operator-start text) (count text))
        stripped (loop [remaining (subs text 0 cut)]
                   (let [shorter (string/replace remaining #"<[^<>]*>" "")]
                     (if (= shorter remaining) remaining (recur shorter))))]
    (str stripped (subs text cut))))

(defn- without-cast-parameters
  "As operator bool."
  [text]
  (let [start (operator-start text)
        parenthesis (when start (string/index-of text "(" start))]
    (if (and parenthesis (re-find #"^operator\s+[A-Za-z_]" (subs text start)))
      (string/trimr (subs text 0 parenthesis))
      text)))

(defn- clean-name [text]
  (-> (string/replace text #"\s+" " ")
      string/trim
      (string/replace #"^[*&\s]+" "")
      without-cast-parameters
      without-template-arguments
      (string/replace #"^::" "")))

(defn- value-name
  "Without array sizes or a function pointer's parentheses."
  [text]
  (or (re-find #"[A-Za-z_][A-Za-z0-9_]*(?:::[A-Za-z_][A-Za-z0-9_]*)*" (clean-name text))
      (clean-name text)))

(defn- macro-call-name? [text]
  (boolean (re-matches #"[A-Z][A-Z0-9_]*" text)))

(defn- qualified
  "An out-of-class Board::read already names its scope."
  [scope-name own-name]
  (if (and scope-name (not (string/includes? own-name "::")))
    (str scope-name "::" own-name)
    own-name))

;; Definitions

(def ^:private match-kinds
  "The capture that says what a match is, tried in this order."
  [:function :function.untyped :function.stored :function.name :type :macro :value :unnamed.namespace :form])

(defn- match-kind [match]
  (some #(when (contains? match %) %) match-kinds))

(defn- class-scopes
  "[{:name :start :end}] by start, named as Ring::Node."
  [type-matches layout]
  (reduce (fn [scopes {:keys [own-name start] :as extent}]
            (conj scopes (-> extent
                             (dissoc :own-name)
                             (assoc :name (qualified (:name (enclosing scopes start)) own-name)))))
          []
          (sort-by :start
                   (keep (fn [{body :type.body type-name :type.name}]
                           (some-> (when body (brace-extent layout body))
                                   (assoc :own-name (clean-name (:text type-name)))))
                         type-matches))))

(defn- outermost
  "Only a macro puts one function inside another, as Lua's vmdispatch does."
  [functions]
  (first (reduce (fn [[kept outer-end] {:keys [body-start body-end] :as function}]
                   (if (and outer-end (< body-start outer-end))
                     [kept outer-end]
                     [(conj kept function) body-end]))
                 [[] nil]
                 functions)))

(defn- function-entries
  "A macro for a signature, as TEST(Suite, Case), names the function by its
  whole call."
  [by-kind layout scopes private-scopes]
  (let [{:keys [tokens positions]} layout
        names (into (sorted-map) (map (fn [{capture :function.name}] [(start-of capture) capture])) (:function.name by-kind))
        macro-calls (into {}
                          (map (fn [{node :function.untyped call :function.call.name}] [(start-of node) call]))
                          (:function.untyped by-kind))
        static-starts (into #{}
                            (keep (fn [{node :function.stored storage :function.storage.name}]
                                    (when (= "static" (:text storage)) (start-of node))))
                            (:function.stored by-kind))
        functions (sort-by :body-start
                           (keep (fn [{node :function body :function.body}]
                                   (when-let [[open close] (brace-block layout body)]
                                     {:node node
                                      :start (start-of node)
                                      :body [open close]
                                      :body-start (nth positions open)
                                      :body-end (nth positions close)}))
                                 (:function by-kind)))]
    (keep (fn [{:keys [start body body-start]}]
            (when-let [[name-start name-capture] (first (rsubseq names < body-start))]
              (when (>= name-start start)
                (let [own-name (clean-name (:text name-capture))
                      scope (enclosing scopes body-start)
                      macro-call (get macro-calls start)
                      macro-defined? (boolean (and macro-call (nil? scope) (macro-call-name? own-name)))]
                  {:name (if macro-defined?
                           (string/replace (:text macro-call) #"\s+" " ")
                           (qualified (:name scope) own-name))
                   :kind (if (and macro-defined? (string/includes? own-name "TEST")) :test :function)
                   :private? (boolean (or (enclosing private-scopes body-start)
                                          (and (nil? scope) (contains? static-starts start))))
                   :line (declaration-line layout (index-at positions name-start))
                   :end-line (:line (nth tokens (second body)))
                   :body body}))))
          (outermost functions))))

(defn- named-entries [kind name-of matches layout scopes private-scopes]
  (map (fn [match]
         (let [node (get match kind)
               name-capture (get match (keyword (str (name kind) ".name")))
               start (start-of node)
               block (when-let [body (:type.body match)] (brace-block layout body))]
           {:name (qualified (:name (enclosing scopes start)) (name-of (:text name-capture)))
            :kind kind
            :private? (boolean (enclosing private-scopes start))
            :line (if (contains? (:directive-lines layout) (:line node))
                    (:line node)
                    (min (:line node) (declaration-line layout (index-at (:positions layout) (start-of name-capture)))))
            :end-line (if block (:line (nth (:tokens layout) (second block))) (last-line node))}))
       matches))

;; Structure

(def ^:private container-types
  "Nodes whose insides are forms of their own."
  #{"namespace_definition" "linkage_specification"})

(defn- top-level-forms
  "A #if block is one form."
  [form-matches {:keys [tokens positions]} text-lines entries]
  (let [name-on-line (reduce (fn [names {entry-name :name :keys [line]}]
                               (if (contains? names line) names (assoc names line entry-name)))
                             {}
                             entries)]
    (->> form-matches
         (map :form)
         (remove #(or (= "comment" (:type %)) (contains? container-types (:type %))))
         (sort-by start-of)
         (mapv (fn [{:keys [line] :as form}]
                 (let [index (index-at positions (start-of form))]
                   (structure/form-span text-lines line (last-line form)
                                        (if (< index (count tokens)) (:text (nth tokens index)) (:type form))
                                        (get name-on-line line))))))))

(defn- tree-structure [matches merged text-lines measuring]
  (let [layout (token-layout merged)
        by-kind (group-by match-kind matches)
        scopes (class-scopes (:type by-kind) layout)
        private-scopes (into [] (keep #(brace-extent layout (:unnamed.namespace %))) (:unnamed.namespace by-kind))
        functions (function-entries by-kind layout scopes private-scopes)
        entries (sort-by (juxt :line :name)
                         (concat functions
                                 (named-entries :type clean-name (:type by-kind) layout scopes private-scopes)
                                 (named-entries :macro clean-name (:macro by-kind) layout [] [])
                                 (named-entries :value value-name (:value by-kind) layout [] private-scopes)))]
    {:definitions (mapv #(dissoc % :body) entries)
     :top-level-forms (top-level-forms (:form by-kind) layout text-lines entries)
     :measured (for [{[open close] :body :keys [kind line end-line] :as entry} functions
                     :when (= :function kind)]
                 [(dissoc entry :body)
                  (structure/measure-span complection-rules merged (inc open) close
                                          (structure/brace-nesting merged (:depths layout) open close)
                                          measuring line end-line)])
     :facts {:identifier-counts (identifier-counts merged)}}))

;; C++ modules

(def ^:private module-marks
  "Text to look for before lexing for modules."
  #"(?m)^\s*(?:export\s+)?(?:module|import)\b")

(defn- module-name
  "{:name :partition}, as geometry.math:vectors, or nil."
  [words]
  (let [[name-words other-words] (split-with #(re-matches #"[A-Za-z_][A-Za-z0-9_]*|[.:]" %) words)
        [module-words partition-words] (split-with #(not= ":" %) name-words)]
    (when (and (seq name-words) (or (empty? other-words) (= "[" (first other-words))))
      {:name (apply str module-words)
       :partition (when (seq partition-words) (apply str (rest partition-words)))})))

(defn- header-unit [[first-word :as words]]
  (cond
    (= "<" first-word) [(apply str (take-while #(not= ">" %) (rest words))) true]
    (and first-word (string/starts-with? first-word "\"")) [(scanner/unquoted first-word) false]))

(defn- statement-end
  "nil when a brace comes before the semicolon."
  [tokens start]
  (loop [index start]
    (when-let [{:keys [kind text]} (scanner/token-at tokens index)]
      (cond
        (string/ends-with? text ";") index
        (and (= :bracket kind) (contains? #{"{" "}"} text)) nil
        :else (recur (inc index))))))

(defn- module-statement
  "{:keyword :export? :words :line :start :end}, or nil."
  [tokens index]
  (let [{:keys [text line]} (nth tokens index)
        previous (scanner/token-at tokens (dec index))
        exported? (= "export" text)
        keyword-index (if exported? (inc index) index)
        keyword-text (:text (scanner/token-at tokens keyword-index))
        end (when (and (contains? #{"module" "import"} keyword-text)
                       (or (nil? previous) (< (:line previous) line)))
              (statement-end tokens keyword-index))
        words (when end (mapv :text (subvec tokens (inc keyword-index) end)))]
    (when (and end (if (= "module" keyword-text)
                     (or (empty? words) (module-name words))
                     (or (header-unit words) (module-name words))))
      {:keyword keyword-text :export? exported? :words words :line line :start index :end end})))

(defn- module-statements [tokens]
  (loop [index 0
         depth 0
         statements []]
    (if-let [{:keys [kind text]} (scanner/token-at tokens index)]
      (if-let [statement (when (zero? depth) (module-statement tokens index))]
        (recur (inc (:end statement)) depth (conj statements statement))
        (recur (inc index)
               (if (= :bracket kind) (max 0 (+ depth (case text ("{" "(" "[") 1 ("}" ")" "]") -1 0))) depth)
               statements))
      statements)))

(defn- module-unit
  "{:name :partition :export? :line}, or nil outside any module."
  [statements]
  (some (fn [{statement-keyword :keyword :keys [export? words line]}]
          (when (= "module" statement-keyword)
            (let [{declared-name :name declared-partition :partition} (module-name words)]
              (when (seq declared-name)
                {:name declared-name :partition declared-partition :export? export? :line line}))))
        statements))

(defn- module-imports
  "An implementation unit also imports its module's interface."
  [statements {own-name :name own-partition :partition :keys [export? line] :as unit}]
  (let [module-import (fn [specifier import-line]
                        {:specifier specifier :kind :import :resolver :cpp-module :brings-all? true :line import-line :binds []})]
    (into (if (and unit (not export?) (nil? own-partition)) [(module-import own-name line)] [])
          (keep (fn [{statement-keyword :keyword :keys [words] statement-line :line}]
                  (when (= "import" statement-keyword)
                    (if-let [[header system?] (header-unit words)]
                      {:specifier header :kind :import :resolver :c-include :system? system? :brings-all? true
                       :line statement-line :binds []}
                      (let [{imported-name :name imported-partition :partition} (module-name words)
                            named (if (seq imported-name) imported-name own-name)]
                        (when (seq named)
                          (module-import (cond-> named imported-partition (str ":" imported-partition))
                                         statement-line)))))))
          statements)))

(defn- export-marks
  "Token indexes, with the braces of export blocks."
  [tokens statement-indexes]
  (let [closes (brace-closes tokens)]
    (into []
          (comp (filter #(and (= "export" (:text (nth tokens %))) (not (contains? statement-indexes %))))
                (mapcat (fn [index]
                          (let [close (when (= "{" (:text (scanner/token-at tokens (inc index))))
                                        (get closes (inc index)))]
                            (if close [index (inc index) close] [index])))))
          (range (count tokens)))))

(defn- blanked-text
  "Keeps the code around in place, for a grammar that doesn't know modules."
  [text text-lines tokens indexes]
  (let [line-starts (vec (reductions + 0 (map #(inc (count %)) text-lines)))
        spans (sort (map (fn [index]
                           (let [{:keys [line column] token-text :text} (nth tokens index)
                                 start (+ (nth line-starts (dec line)) (dec column))]
                             [start (+ start (count token-text))]))
                         indexes))]
    (loop [remaining spans
           written 0
           parts []]
      (if-let [[start end] (first remaining)]
        (recur (rest remaining) end (conj parts (subs text written start) (apply str (repeat (- end start) " "))))
        (apply str (conj parts (subs text written)))))))

;; Code an #if 0 leaves out

(defn- conditions
  "[word condition] by line. The condition is nil unless it is a lone number."
  [tokens]
  (into {}
        (keep (fn [line-tokens]
                (let [[{:keys [kind text line]} {condition :text condition-kind :kind} :as directive] line-tokens
                      [_ word] (when (= :reader kind) (re-matches #"#\s*(ifdef|ifndef|if|elifdef|elifndef|elif|else|endif)" text))]
                  (when word
                    [line [word (when (and (= 2 (count directive)) (= :number condition-kind)) condition)]]))))
        (partition-by :line tokens)))

(defn- find-dead-lines
  "What #if 0 and the #else of #if 1 leave out."
  [text text-lines language]
  (when (re-find #"(?m)^\s*#\s*if\s+[01]\b" text)
    (let [condition-at (conditions (scanner/significant (scanner/token-stream language text-lines)))
          dead? (fn [branches] (boolean (some #{:dead :passed} branches)))]
      (loop [line 1
             branches () ; one for each open #if, :dead, :live, :taken once an #if 1 is, or :passed after it
             found #{}]
        (if (> line (count text-lines))
          found
          (let [[word condition] (get condition-at line)
                enclosing (if (and word (not (string/starts-with? word "if"))) (rest branches) branches)
                after (case word
                        nil branches
                        ("if" "ifdef" "ifndef") (conj branches (case condition "0" :dead "1" :taken :live))
                        "endif" enclosing
                        (conj enclosing (if (contains? #{:taken :passed} (first branches)) :passed :live)))]
            (recur (inc line) after (cond-> found (dead? enclosing) (conj line)))))))))

(defn- without-lines [text text-lines dead-lines]
  (if (seq dead-lines)
    (string/join "\n" (map-indexed (fn [index line-text] (if (contains? dead-lines (inc index)) "" line-text)) text-lines))
    text))

(defn- module-reading
  "{:unit :imports :parsed-text}."
  [language text text-lines]
  (if (and (= :cpp language) (re-find module-marks text))
    (let [tokens (scanner/significant (scanner/token-stream :cpp text-lines))
          statements (module-statements tokens)
          unit (module-unit statements)
          statement-indexes (into #{} (mapcat (fn [{:keys [start end]}] (range start (inc end)))) statements)]
      {:unit (some-> unit (dissoc :line))
       :imports (module-imports statements unit)
       :parsed-text (blanked-text text text-lines tokens (into statement-indexes (export-marks tokens statement-indexes)))})
    {:imports [] :parsed-text text}))

;; Reading a file

(defn read-file [language-id path text {:keys [parse-tree] :as options}]
  (let [normalized-text (source/normalize-text text)
        text-lines (source/split-lines normalized-text)
        language (file-language language-id path text-lines)
        dead-lines (find-dead-lines normalized-text text-lines language)
        live-text (without-lines normalized-text text-lines dead-lines)
        {:keys [unit imports parsed-text]} (module-reading language live-text (source/split-lines live-text))
        matches (if parse-tree (parse-tree language parsed-text (get queries language)) [])]
    (cond-> (structure/read-structured language path normalized-text (assoc options :dead-lines dead-lines)
                                       (fn [tokens] (into (includes (scanner/significant tokens)) imports))
                                       (fn [tokens _text-lines measuring]
                                         (tree-structure matches tokens text-lines measuring)))
      unit (assoc :module unit))))

(def adapter
  {:read (partial read-file :c)
   :link link/with-companions
   :manifests resolve/manifests
   :index resolve/index
   :resolvers resolve/resolvers})
