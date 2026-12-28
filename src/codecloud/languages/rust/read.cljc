(ns codecloud.languages.rust.read
  "Reads Rust for its items, the modules it declares, and the paths it
  writes. codecloud.languages.rust.link finds where those lead."
  (:require [clojure.string :as string]
            [codecloud.languages.rust.link :as link]
            [codecloud.languages.rust.names :as names :refer [rust-macro rust-name rust-segment rust-type?]]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure
             :refer [closing? laid-out mark? measured-entries opening? partner stop-at text-at]]))

(def ^:private complection-rules
  ;; Each arm of a match is a branch. Unsafe code and what threads share are
  ;; state the compiler doesn't watch over.
  {:decisions #{"if" "for" "while" "loop"}
   :decision-operators #{"=>"}
   :asynchronous-words #{"async" "await"}
   :asynchronous-calls #{"spawn" "spawn_blocking" "spawn_local" "block_on" "channel" "scope" "par_iter"
                         "into_par_iter"}
   :state-words #{"unsafe" "static"}
   :state-calls #{"lock" "borrow_mut" "with_borrow_mut" "store" "swap" "fetch_add" "fetch_sub" "fetch_update"
                  "compare_exchange" "compare_exchange_weak" "set_var" "remove_var" "transmute"}})

;; Brackets and what they hold

(defn- past-arguments
  "Past <...>."
  [{:keys [tokens] :as layout} index end]
  (if-not (mark? layout index #{"<"})
    index
    (loop [position index
           depth 0]
      (if (>= position end)
        end
        (let [deeper (case (text-at layout position) "<" (inc depth) ">" (dec depth) depth)]
          (cond
            (zero? deeper) (inc position)
            (opening? (nth tokens position)) (recur (inc (partner layout position)) deeper)
            :else (recur (inc position) deeper)))))))

(defn- body-open
  "The { or ; that ends an item's head. A brace right after < is a constant
  argument."
  [layout start end]
  (loop [index (stop-at layout start end #{"{" ";"})]
    (if (and (mark? layout index #{"{"}) (mark? layout (dec index) #{"<"}))
      (recur (stop-at layout (inc (partner layout index)) end #{"{" ";"}))
      index)))

;; Items

(def ^:private testing-attributes
  "As in #[test] and #[tokio::test]."
  #{"test" "rstest" "test_case" "quickcheck" "bench" "wasm_bindgen_test"})

(defn- past-attributes
  "[index {:test? :file :files}]. :files come from cfg_attr, one for each platform."
  [{:keys [tokens] :as layout} start end]
  (loop [index start
         attributes {}]
    (let [open (inc index)]
      (if (and (< index end) (= :reader (:kind (nth tokens index))) (mark? layout index #{"#"}) (mark? layout open #{"["}))
        (let [close (partner layout open)
              path-end (loop [position (inc open)] (if (= "::" (text-at layout (inc position))) (recur (+ 2 position)) position))
              attribute (text-at layout path-end)
              file-at (fn [index]
                        (when (and (= "path" (text-at layout index)) (= "=" (text-at layout (inc index))))
                          (scanner/unquoted (or (text-at layout (+ 2 index)) ""))))
              file (file-at path-end)]
          (recur (inc close)
                 (cond-> attributes
                   (contains? testing-attributes attribute) (assoc :test? true)
                   file (assoc :file file)
                   (= "cfg_attr" attribute) (update :files (fnil into []) (keep file-at) (range path-end close)))))
        [index attributes]))))

(defn- past-visibility
  "[index public?]."
  [layout index]
  (cond
    (not (mark? layout index #{"pub"})) [index false]
    (mark? layout (inc index) #{"("}) [(inc (partner layout (inc index))) true]
    :else [(inc index) true]))

(defn- past-qualifiers
  "Past words such as async and unsafe."
  [{:keys [tokens] :as layout} start]
  (loop [index start]
    (let [following (text-at layout (inc index))]
      (cond
        (mark? layout index #{"default" "async" "unsafe" "safe" "auto"}) (recur (inc index))
        (and (mark? layout index #{"const"}) (contains? #{"fn" "async" "unsafe" "extern"} following)) (recur (inc index))
        (and (mark? layout index #{"extern"}) (= "fn" following)) (recur (inc index))
        (and (mark? layout index #{"extern"}) (= :string (:kind (get tokens (inc index)))) (= "fn" (text-at layout (+ 2 index))))
        (recur (+ 2 index))
        :else index))))

(defn- written-in
  "As tests::Level::draw."
  [{:keys [scope owner]} own-name]
  (string/join "::" (concat scope (when owner [owner]) [own-name])))

(defn- with-entry [found {:keys [tokens]} context {:keys [kind start last-index public?] own-name :name :as entry}]
  (cond-> found
    own-name (update :entries conj
                     (merge {:name (written-in context own-name)
                             :kind kind
                             :private? (not (or public? (:public? context)))
                             :line (:line (nth tokens start))
                             :end-line (:line (nth tokens (min last-index (dec (count tokens)))))}
                            (select-keys entry [:measure])))))

(defn- function-item
  [{:keys [tokens depths] :as layout} found context {:keys [start keyword-index end attributes public?]}]
  (let [open (body-open layout (+ 2 keyword-index) end)
        close (if (mark? layout open #{"{"}) (partner layout open) open)]
    [(inc close)
     (with-entry found layout context
       (cond-> {:name (rust-name (get tokens (inc keyword-index))) :kind (if (:test? attributes) :test :function)
                :start start :last-index close :public? public?}
         (and (> close open) (not (:test? attributes)))
         (assoc :measure {:start (inc open) :end (min close (count tokens))
                          :nesting (structure/brace-nesting tokens depths open (min close (count tokens)))})))]))

(defn- variant-indexes [{:keys [tokens] :as layout} open close]
  (loop [start (inc open)
         found []]
    (let [[index] (past-attributes layout start close)]
      (if (>= index close)
        found
        (recur (inc (stop-at layout index close #{","}))
               (cond-> found (rust-name (nth tokens index)) (conj index)))))))

(declare read-items path-from)

(defn- type-item
  "The type an alias stands for goes among the :aliases."
  [{:keys [tokens] :as layout} found context {:keys [start keyword-index end public?]}]
  (let [head (text-at layout keyword-index)
        open (if (= "type" head)
               (stop-at layout (inc keyword-index) end #{";"})
               (body-open layout (+ 2 keyword-index) end))
        close (if (mark? layout open #{"{"}) (partner layout open) open)
        own-name (rust-name (get tokens (inc keyword-index)))
        named (when (and own-name (= "type" head) (not (:owner context)))
                (path-from layout (inc (stop-at layout (past-arguments layout (+ 2 keyword-index) open) open #{"="}))))]
    [(inc close)
     (cond-> found
       (seq named) (update :aliases conj {:scope (:scope context) :name (written-in context own-name) :path named
                                                 :line (:line (nth tokens keyword-index))})
       (= "enum" head) (update :passed into (variant-indexes layout open (min close (count tokens))))
       ;; An associated type only matters to its impl.
       (not (and (= "type" head) (:owner context)))
       (with-entry layout context {:name own-name :kind :type
                                   :start start :last-index close :public? public?}))]))

(defn- value-item
  "static ref of lazy_static! too."
  [{:keys [tokens] :as layout} found context {:keys [start keyword-index end public?]}]
  (let [name-index (if (mark? layout (inc keyword-index) #{"mut" "ref"}) (+ 2 keyword-index) (inc keyword-index))
        own-name (rust-name (get tokens name-index))
        close (stop-at layout name-index end #{";"})]
    [(inc close)
     (with-entry found layout context {:name own-name :kind :value :start start :last-index close :public? public?})]))

(defn- members-item [{:keys [tokens] :as layout} found context {:keys [start keyword-index end public?]}]
  (let [open (body-open layout (inc keyword-index) end)
        close (if (mark? layout open #{"{"}) (partner layout open) open)
        header (subvec tokens (inc keyword-index) (min open (count tokens)))
        trait? (= "trait" (text-at layout keyword-index))
        path (or (names/rust-implemented header) ["impl"])
        for-trait? (some (fn [[{:keys [text]} following]] (and (= "for" text) (not= "<" (:text following)))) (partition-all 2 1 header))
        inside (assoc context :owner (peek path) :public? (boolean (or trait? for-trait?)))]
    [(inc close)
     (cond-> found
       trait? (with-entry layout context {:name (rust-name (get tokens (inc keyword-index))) :kind :type
                                          :start start :last-index close :public? public?})
       true (update :owners conj {:scope (:scope context) :path path})
       true (update :regions conj {:start open :end close :scope (:scope context) :owner path})
       (> close open) (->> (read-items layout (inc open) (min close (count tokens)) inside)))]))

(defn- module-item
  "In braces here, or in a file of its own."
  [{:keys [tokens] :as layout} found context {:keys [keyword-index end attributes]}]
  (let [own-name (rust-name (get tokens (inc keyword-index)))
        open (stop-at layout (inc keyword-index) end #{"{" ";"})
        close (if (mark? layout open #{"{"}) (partner layout open) open)
        scope (conj (:scope context) own-name)]
    [(inc close)
     (cond
       (nil? own-name) found
       (> close open) (->> (-> found
                               (update :inline conj scope)
                               (update :regions conj {:start open :end close :scope scope}))
                           (read-items layout (inc open) (min close (count tokens)) (assoc context :scope scope)))
       :else (let [declaration {:scope (:scope context) :name own-name :line (:line (nth tokens keyword-index))}
                   {:keys [file files]} attributes]
               ;; Where no condition holds, the module's own name decides.
               (update found :declares into
                       (map #(cond-> declaration % (assoc :file %)))
                       (cons file files))))]))

(defn- macro-rules-item [{:keys [tokens] :as layout} found context {:keys [start keyword-index end]}]
  (let [own-name (rust-name (get tokens (inc keyword-index)))
        open (stop-at layout (+ 2 keyword-index) end #{"{" "(" "["})
        close (partner layout open)]
    [(inc close)
     (cond-> (update found :regions conj {:start open :end close :scope (:scope context) :macro? true})
       own-name (with-entry layout context {:name (str own-name "!") :kind :macro :start start :last-index close :public? true}))]))

(defn- called-item
  "The braces of thread_local! and cfg_if! hold more items."
  [{:keys [tokens] :as layout} found context {:keys [keyword-index]}]
  (let [open (inc keyword-index)
        close (partner layout open)]
    [(inc close)
     (cond->> found
       (mark? layout open #{"{"}) (read-items layout (inc open) (min close (count tokens)) (assoc context :called? true)))]))

(defn- foreign-item
  "An extern block, or an extern crate."
  [{:keys [tokens] :as layout} found context {:keys [keyword-index end]}]
  (let [open (stop-at layout (inc keyword-index) end #{"{" ";"})
        close (if (mark? layout open #{"{"}) (partner layout open) open)]
    [(inc close)
     (cond->> found
       (> close open) (read-items layout (inc open) (min close (count tokens)) context))]))

(defn- item-at
  "[next found]."
  [{:keys [tokens] :as layout} found context {:keys [keyword-index end] :as item}]
  (let [{:keys [kind text] :as token} (get tokens keyword-index)
        read-item (case (when (= :special kind) text)
                    "fn" (when (rust-name (get tokens (inc keyword-index))) function-item)
                    ("struct" "union" "enum" "type") type-item
                    ("const" "static") value-item
                    ("trait" "impl") members-item
                    "mod" module-item
                    "extern" foreign-item
                    "macro_rules!" macro-rules-item
                    "use" (fn [& _] [(inc (stop-at layout keyword-index end #{";"})) found])
                    (when (rust-macro token) called-item))]
    (cond
      read-item (read-item layout found context item)
      (and (:called? context) (= "{" text))
      [(inc (partner layout keyword-index))
       (read-items layout (inc keyword-index) (min end (partner layout keyword-index)) context found)]
      (opening? token) [(inc (partner layout keyword-index)) found]
      :else [(inc keyword-index) found])))

(defn- read-items
  "`context` holds the :scope of inline modules, the :owner whose members
  these are, and :public? when it holds for all, as in a trait."
  [{:keys [tokens] :as layout} start end context found]
  (loop [index start
         found found]
    (cond
      (>= index end) found
      ;; For the whole file or module, as #![allow(dead_code)].
      (mark? layout index #{"#!"}) (recur (inc (partner layout (inc index))) found)
      :else
      (let [[item-start attributes] (past-attributes layout index end)
            [after-visibility public?] (past-visibility layout item-start)
            keyword-index (past-qualifiers layout after-visibility)
            known (count (:entries found))
            ;; An item starts at its attributes, as a Python function does at
            ;; its decorators.
            [after found] (item-at layout found context {:start index :keyword-index keyword-index :end end
                                                         :attributes attributes :public? public?})
            after (max after (inc index))
            {:keys [kind text]} (get tokens keyword-index)]
        (recur after
               (cond-> found
                 ;; A module's items are forms of their own, as in a C++
                 ;; namespace.
                 (and (nil? (:owner context)) (< item-start end)
                      (not (and (= "mod" text) (mark? layout (+ 2 keyword-index) #{"{"})))
                      (contains? #{:special :reader} kind))
                 (update :forms conj {:start index :end (min after end) :head text
                                      :name (:name (get (:entries found) known))})))))))

;; What a use statement brings

(defn- use-leaves
  "[{:path :local :line}], or {:path :all? true :line} for a *."
  [{:keys [tokens] :as layout} start end prefix]
  (loop [index start
         path prefix]
    (let [text (text-at layout index)
          line (:line (get tokens index))
          leaf (fn [path] {:path path
                           :line line
                           :local (cond
                                    (= "as" (text-at layout (inc index))) (rust-name (get tokens (+ 2 index)))
                                    (= "self" (peek path)) (peek (pop path))
                                    :else (peek path))})]
      (cond
        (>= index end) []
        (= "::" text) (recur (inc index) (if (= index start) (if (seq prefix) prefix [""]) path))
        (= "*" text) [{:path path :all? true :line line}]
        (= "{" text) (let [close (min end (partner layout index))]
                       (loop [from (inc index)
                              found []]
                         (if (>= from close)
                           found
                           (let [to (stop-at layout from close #{","})]
                             (recur (inc to) (into found (use-leaves layout from to path)))))))
        (rust-segment (nth tokens index)) (let [path (conj path (rust-segment (nth tokens index)))]
                                            (if (= "::" (text-at layout (inc index)))
                                              (recur (+ 2 index) path)
                                              [(leaf path)]))
        :else []))))

(defn- used-at
  "{:end :leaves}."
  [layout index block-end]
  (let [end (stop-at layout index block-end #{";"})]
    {:end end
     :leaves (map (fn [{:keys [path] :as leaf}]
                    (if (and (= "self" (peek path)) (next path)) (update leaf :path pop) leaf))
                  (if (= "extern" (text-at layout index))
                    (use-leaves layout (+ 2 index) end [""])
                    (use-leaves layout (inc index) end [])))}))

(defn- brings?
  "Not the use in Token![use] or in impl Trait + use<'a>."
  [{:keys [tokens] :as layout} index]
  (let [following (text-at layout (inc index))]
    (and (= :special (:kind (nth tokens index)))
         (case (text-at layout index)
           "use" (not= "<" following)
           "extern" (= "crate" following)
           false)
         (or (zero? index) (contains? #{";" "{" "}" "]" ")" "pub"} (text-at layout (dec index)))))))

;; Names a function keeps to itself

(defn- pattern-names
  "As seed in Some(seed). The field in Level { width: wide } gets none."
  [{:keys [tokens]} start end]
  (loop [index start
         holders ()
         found []]
    (if (>= index end)
      found
      (let [{:keys [text] :as token} (nth tokens index)
            written (rust-name token)
            following (:text (get tokens (inc index)))]
        (recur (inc index)
               (cond (opening? token) (cons text holders) (closing? token) (rest holders) :else holders)
               (cond-> found
                 (and written
                      (not (rust-type? written))
                      (not (contains? #{"." "::"} (:text (get tokens (dec index)))))
                      (not (contains? #{"::" "(" "{"} following))
                      (not (and (= ":" following) (= "{" (first holders)))))
                 (conj index)))))))

(defn- kept
  "{:from :end :names :indexes}."
  [{:keys [tokens] :as layout} pattern-start pattern-end from end]
  (let [indexes (pattern-names layout pattern-start pattern-end)]
    {:from from :end end :indexes indexes :names (into #{} (map #(rust-name (nth tokens %))) indexes)}))

(defn- block-after
  "[open close], or nil."
  [layout index end]
  (let [open (stop-at layout index end #{"{"})]
    (when (< open end) [open (partner layout open)])))

(defn- kept-by-function [{:keys [tokens] :as layout} index]
  (let [end (count tokens)
        open (stop-at layout (past-arguments layout (+ 2 index) end) end #{"("})
        body (when (< open end) (body-open layout (inc (partner layout open)) end))]
    (when (and body (mark? layout body #{"{"}))
      [(assoc (kept layout (inc open) (partner layout open) body (partner layout body)) :function? true)])))

(defn- kept-by-let
  "To the end of its block, or for if let and while let, within theirs."
  [layout index block-end]
  (let [pattern-end (stop-at layout (inc index) block-end #{"=" ":" ";"})]
    (if (mark? layout (dec index) #{"if" "while" "&&" "||" "("})
      (when-let [[open close] (block-after layout pattern-end block-end)]
        [(kept layout (inc index) pattern-end open close)])
      [(kept layout (inc index) pattern-end (inc (stop-at layout pattern-end block-end #{";"})) block-end)])))

(defn- kept-by-loop [layout index block-end]
  (let [in-index (stop-at layout (inc index) block-end #{"in" "{" ";"})]
    (when (mark? layout in-index #{"in"})
      (when-let [[open close] (block-after layout in-index block-end)]
        [(kept layout (inc index) in-index open close)]))))

(defn- kept-by-match
  "For each arm."
  [layout index block-end]
  (when-let [[open close] (block-after layout (inc index) block-end)]
    (loop [start (inc open)
           found []]
      (let [arrow (stop-at layout start close #{"=>"})
            guard (stop-at layout start arrow #{"if"})
            body (inc arrow)
            body-end (if (mark? layout body #{"{"}) (partner layout body) (stop-at layout body close #{","}))]
        (if (>= arrow close)
          found
          (recur (inc (if (and (mark? layout body #{"{"}) (mark? layout (inc body-end) #{","})) (inc body-end) body-end))
                 (conj found (assoc (kept layout start guard guard body-end) :arm start))))))))

(def ^:private before-closures
  "What can stand before a closure's |. A bitwise or follows a value."
  #{"(" "[" "{" "}" "," ";" "=" "=>" "return" "move" "async" "static" "&&" "||" ":" "in" "else" "&" "!" "break" "+" "=="})

(defn- kept-by-closure [{:keys [tokens] :as layout} index block-end]
  (let [close (stop-at layout (inc index) block-end #{"|"})
        body (if (mark? layout (inc close) #{"->"}) (stop-at layout close block-end #{"{"}) (inc close))]
    (when (< close block-end)
      [(kept layout (inc index) close body
             (if (mark? layout body #{"{"})
               (partner layout body)
               (stop-at layout body (count tokens) #{"," ";" ")" "]" "}"})))])))

(defn- keeps-at [{:keys [tokens] :as layout} index block-end arm?]
  (let [{:keys [kind text]} (nth tokens index)]
    (case kind
      :special (case text
                 "fn" (when (= :definition (:kind (get tokens (inc index)))) (kept-by-function layout index))
                 "let" (kept-by-let layout index block-end)
                 "for" (kept-by-loop layout index block-end)
                 "match" (kept-by-match layout index block-end)
                 nil)
      :text (when (and (= "|" text) (not arm?)
                       (or (zero? index) (contains? before-closures (text-at layout (dec index)))))
              (kept-by-closure layout index block-end))
      nil)))

(defn- kept?
  "Whether a function around keeps the name to itself. It sees nothing its
  own frame lacks."
  [frames written]
  (loop [[{:keys [names function?] :as frame} & outer] frames]
    (cond
      (nil? frame) false
      (contains? names written) true
      function? false
      :else (recur outer))))

;; Paths the code writes

(defn- path-from
  "As [\"level\" \"Level\" \"draw\"], without type arguments. <Level as
  Draw>::draw goes by Draw, <Level>::draw by Level."
  [{:keys [tokens] :as layout} start]
  (loop [index start
         path []]
    (let [token (get tokens index)
          segment (or (rust-segment token) (rust-macro token))
          path (cond-> path segment (conj segment))
          joint (inc index)
          after (if (= "::" (text-at layout joint))
                  (past-arguments layout (inc joint) (count tokens))
                  (past-arguments layout joint (count tokens)))
          cast? (and (or (= "as" (text-at layout (dec start)))
                         (and (= "<" (text-at layout (dec start)))
                              (not= "::" (text-at layout (- start 2)))
                              (nil? (rust-name (get tokens (- start 2))))))
                     (= ">" (text-at layout after))
                     (= "::" (text-at layout (inc after))))]
      (cond
        (and (= "::" (text-at layout joint)) (= (inc joint) after))
        (if (or (rust-segment (get tokens after)) (rust-macro (get tokens after))) (recur after path) path)
        (and (not= joint after) (= "::" (text-at layout after))) (recur (inc after) path)
        cast? (recur (+ 2 after) path)
        :else path))))

(defn- member-path
  "For self.name() in an impl, or nil."
  [{:keys [tokens] :as layout} index owner]
  (when (and owner
             (= "self" (text-at layout (- index 2)))
             (not (contains? #{"." "::"} (text-at layout (- index 3))))
             (contains? #{"(" "::"} (text-at layout (inc index))))
    (conj owner (rust-name (nth tokens index)))))

(defn- written-path
  "nil for a field, a parameter, or the middle of a path."
  [{:keys [tokens] :as layout} index owner frames]
  (let [token (nth tokens index)
        before (text-at layout (dec index))
        following (text-at layout (inc index))
        written (rust-name token)]
    (cond
      (= "." before) (when written (member-path layout index owner))
      (and (= "::" before) (or (rust-segment (get tokens (- index 2))) (= ">" (text-at layout (- index 2))))) nil
      (= "::" before) (into [""] (path-from layout index))
      (rust-macro token) [(:text token)]
      (= "::" following) (when (or written (contains? #{"crate" "super" "self" "Self"} (:text token)))
                           (let [path (path-from layout index)]
                             (cond
                               (not= "Self" (first path)) path
                               owner (into owner (rest path)))))
      (or (nil? written) (= :definition (:kind token)) (= "$" before)
          ;; An associated type, an attribute, or a macro's argument by name.
          (and (= "=" following) (contains? #{"<" "," "("} before))
          (and (contains? #{"const" "static"} before) (not= "*" (text-at layout (- index 2))))
          (and (= ":" following) (not (rust-type? written)))
          (kept? frames written)) nil
      (contains? #{"as" "<"} before) (path-from layout index)
      :else [written])))

(defn- still-open [frames index]
  (if (and (seq frames) (< (:end (first frames)) index))
    (recur (rest frames) index)
    frames))

(defn- names-written
  "{:written {scope {path [uses line implied]}} :uses}. `implied` counts
  self and Self. `passed` are the indexes of declared names."
  [{:keys [tokens] :as layout} regions passed]
  (let [total (count tokens)
        region-at (into {} (map (juxt :start identity)) regions)]
    (loop [index 0
           inside ()            ; the regions around, the innermost first
           blocks ()            ; the open { around
           frames ()
           waiting {}           ; {index frames} that begin there
           passed (set passed)
           arms #{}
           written {}
           uses []]
      (if (>= index total)
        {:written written :uses uses}
        (let [inside (cond->> (still-open inside index)
                       (contains? region-at index) (cons (get region-at index)))
              {:keys [scope owner macro?] :or {scope []}} (first inside)
              owner (or owner (when (= scope (:scope (second inside))) (:owner (second inside))))
              blocks (cond->> (still-open blocks index)
                       (mark? layout index #{"{"}) (cons {:end (partner layout index)}))
              block-end (:end (first blocks) total)
              frames (into (still-open frames index) (get waiting index))
              text (text-at layout index)
              skip (fn [to] {:to to})
              {:keys [to brought]} (cond
                                     (and (= :reader (:kind (nth tokens index))) (contains? #{"#" "#!"} text))
                                     (skip (inc (partner layout (inc index))))
                                     (and (= "pub" text) (mark? layout (inc index) #{"("})) (skip (inc (partner layout (inc index))))
                                     (and (not macro?) (brings? layout index))
                                     (let [{:keys [end leaves]} (used-at layout index block-end)]
                                       {:to (inc end) :brought (map #(assoc % :scope scope :inner? (boolean (some :function? frames))) leaves)}))]
          (if to
            (recur (max to (inc index)) inside blocks frames waiting passed arms written (into uses brought))
            (let [keeps (when-not macro? (keeps-at layout index block-end (contains? arms index)))
                  path (when-not (contains? passed index) (written-path layout index owner frames))
                  ;; In a macro's body only $crate paths are sure.
                  path (if macro?
                         (when (and (= "crate" (first path)) (= "$" (text-at layout (dec index)))) path)
                         path)]
              (recur (inc index)
                     inside
                     blocks
                     frames
                     (reduce (fn [waiting {:keys [from] :as frame}] (update waiting from conj frame)) waiting keeps)
                     (into passed (mapcat :indexes) keeps)
                     (into arms (keep :arm) keeps)
                     (cond-> written
                       (seq path) (update-in [scope path]
                                             (fn [[use-count line implied]]
                                               [(inc (or use-count 0))
                                                (or line (:line (nth tokens index)))
                                                (cond-> (or implied 0) (contains? #{"." "Self"} (if (= "Self" text) text (text-at layout (dec index)))) inc)])))
                     uses))))))))

;; A file

(defn- name-chains
  "Joined by dots, whatever joins them in the code."
  [tokens]
  (let [layout {:tokens tokens}]
    (loop [index 0
           found []]
      (if (>= index (count tokens))
        found
        (let [token (nth tokens index)]
          (if-not (or (rust-segment token) (rust-macro token))
            (recur (inc index) found)
            (let [[parts end] (loop [parts [(or (rust-segment token) (rust-macro token))]
                                     end (inc index)]
                                (let [following (get tokens (inc end))]
                                  (if (and (mark? layout end #{"." "::"}) (or (rust-segment following) (rust-macro following)))
                                    (recur (conj parts (or (rust-segment following) (rust-macro following))) (+ 2 end))
                                    [parts end])))]
              (recur end (conj found {:name (string/join "." parts) :index index :called? (= "(" (text-at layout end))})))))))))

(defn- joined [path]
  (string/join "::" path))

(defn- rust-structure
  "With the paths as :rust-paths."
  [tokens text-lines measuring]
  (let [layout (laid-out tokens)
        {:keys [entries forms declares inline owners aliases regions passed]}
        (read-items layout 0 (count tokens) {:scope []}
                    {:entries [] :forms [] :declares [] :inline [] :owners [] :aliases [] :regions [] :passed []})
        {:keys [written uses]} (names-written layout regions passed)
        scoped #(update % :scope joined)]
    {:definitions (mapv #(dissoc % :measure) entries)
     :top-level-forms (mapv (fn [{:keys [start end head] form-name :name}]
                              (structure/form-span text-lines (:line (nth tokens start)) (:line (nth tokens (dec end))) head form-name))
                            forms)
     :measured (measured-entries complection-rules tokens measuring entries)
     :facts {:local-references {}
             :rust-paths {:declares (mapv scoped declares)
                          :inline (mapv joined inline)
                          :owners (into [] (comp (map scoped) (map #(update % :path joined)) (distinct)) owners)
                          :aliases (mapv #(update (scoped %) :path joined) aliases)
                          :uses (mapv #(update (scoped %) :path joined) uses)
                          ;; In the order of the code, so the link needs no
                          ;; sorting.
                          :written (->> (for [[scope paths] written, [path [use-count line implied]] paths]
                                          [(joined scope) (joined path) use-count line implied])
                                        (sort-by (fn [[scope path _use-count line]] [(count scope) scope line path]))
                                        vec)}}}))

(defn- item-comment?
  "As ///, where //! speaks of the file."
  [block]
  (boolean (re-find #"^\s*(?:///(?!/)|/\*\*(?![*/]))" (:text (first block)))))

(defn- file-comment? [block]
  (boolean (re-find #"^\s*(?://|/\*)!" (:text (first block)))))

(defn- opening-section
  "Up to the next heading or example."
  [[first-line & more-lines]]
  (cons (string/replace (or first-line "") #"^#+\s+" "")
        (take-while #(not (re-find #"^(?:#+\s|```)" %)) more-lines)))

(defn- read-file [path text options]
  (structure/read-structured :rust path text (assoc options
                                                    :joined-tokens identity
                                                    :chains-in name-chains
                                                    :doc-rules {:doc-lines opening-section
                                                                :file-comment? file-comment?
                                                                :item-comment? item-comment?})
                             (constantly [])
                             rust-structure))

(def adapter {:read read-file :link link/with-modules :manifests link/manifests})
