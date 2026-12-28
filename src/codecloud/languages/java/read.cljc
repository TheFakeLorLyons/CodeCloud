(ns codecloud.languages.java.read
  "Reads Java for its types, their members, and the names it writes, each with
  the type it is of. codecloud.languages.java.link finds where those lead."
  (:require [clojure.string :as string]
            [codecloud.languages.java.link :as link]
            [codecloud.languages.java.names :refer [java-name java-parts type-name? type-words]]
            [codecloud.languages.structure :as structure
             :refer [laid-out mark? measured-entries partner stop-at text-at]]))

(def ^:private complection-rules
  {:decisions #{"if" "for" "while" "case" "catch"}
   :decision-operators #{"?"}
   :asynchronous-words #{"synchronized"}
   :asynchronous-calls #{"submit" "execute" "invokeAll" "supplyAsync" "runAsync" "thenApply" "thenAccept" "thenCompose"
                         "thenCombine" "startVirtualThread" "parallelStream" "wait" "notify" "notifyAll"}
   :state-words #{"volatile"}
   :state-calls #{"lock" "unlock" "getAndSet" "compareAndSet" "incrementAndGet" "getAndIncrement" "decrementAndGet"
                  "getAndDecrement" "addAndGet" "getAndAdd" "updateAndGet" "getAndUpdate" "setAccessible"}})

(defn- without-wildcards
  "The ? of List<?> is no question."
  [tokens]
  (into []
        (map (fn [[{:keys [text] :as token} {previous :text} {following :text}]]
               (if (and (= "?" text) (contains? #{"<" ","} previous) (contains? #{">" "," "extends" "super"} following))
                 (assoc token :kind :keyword)
                 token)))
        (map vector tokens (cons nil tokens) (concat (rest tokens) [nil]))))

;; Types and names as they are written

(defn- past-annotations [{:keys [tokens] :as layout} start]
  (loop [index start]
    (if (= :reader (:kind (get tokens index)))
      (recur (if (mark? layout (inc index) #{"("}) (inc (partner layout (inc index))) (inc index)))
      index)))

(defn- past-type-arguments
  "Past <...>, or `index` when it only compares."
  [{:keys [tokens] :as layout} index]
  (if-not (mark? layout index #{"<"})
    index
    (loop [position (inc index)
           depth 1]
      (let [{:keys [kind text] :as token} (get tokens position)]
        (cond
          (zero? depth) position
          (= "<" text) (recur (inc position) (inc depth))
          (= ">" text) (recur (inc position) (dec depth))
          (= :reader kind) (recur (past-annotations layout position) depth)
          (or (java-name token) (= :keyword kind) (contains? #{"," "." "&" "[" "]" "extends" "super"} text)) (recur (inc position) depth)
          :else index)))))

(defn- chain-from
  "[names end] for a.b.Level::draw at `start`. names is empty for int."
  [{:keys [tokens] :as layout} start]
  (loop [index start
         names []]
    (let [{:keys [kind text] :as token} (get tokens index)
          named (or (java-name token) (when (contains? #{"this" "super" "new"} text) text))
          joiner (inc index)
          ;; As in List.<Cell>of() and Ring<Cell>::new.
          after (if (= "." (text-at layout joiner)) (past-type-arguments layout (inc joiner)) (inc joiner))
          goes-on? (and (mark? layout joiner #{"." "::"})
                        (or (java-name (get tokens after)) (contains? #{"this" "super" "new"} (text-at layout after))))]
      (cond
        (and named goes-on?) (recur after (conj names named))
        named [(conj names named) joiner]
        (= :keyword kind) [[] joiner]
        :else [names index]))))

(defn- type-at
  "[names end], past the type's arguments and brackets, or nil."
  [{:keys [tokens] :as layout} start]
  (let [start (past-annotations layout start)
        [names chain-end] (chain-from layout start)]
    (when (> chain-end start)
      (loop [index (past-annotations layout (past-type-arguments layout chain-end))]
        (cond
          (and (mark? layout index #{"["}) (mark? layout (inc index) #{"]"})) (recur (+ 2 index))
          (= "..." (text-at layout index)) (recur (inc index))
          ;; As in Outer<A>.Inner<B>.
          (and (= "." (text-at layout index)) (java-name (get tokens (inc index))))
          (let [[inner inner-end] (chain-from layout (inc index))]
            [(into names inner) (past-type-arguments layout inner-end)])
          :else [names index])))))

;; Members

(defn- block-end
  "The } of the block at `index`, or `index` when none opens there."
  [layout index]
  (if (mark? layout index #{"{"}) (min (partner layout index) (dec (count (:tokens layout)))) index))

(def ^:private modifiers
  #{"public" "private" "protected" "static" "final" "abstract" "default" "native" "synchronized" "transient" "volatile"
    "strictfp" "sealed" "non-sealed"})

(def ^:private testing-annotations
  #{"@Test" "@ParameterizedTest" "@RepeatedTest" "@TestFactory" "@TestTemplate" "@Property"})

(defn- past-modifiers
  "[index words], the words holding its annotations too."
  [{:keys [tokens] :as layout} start]
  (loop [index start
         words #{}]
    (let [{:keys [kind text]} (get tokens index)]
      (cond
        (= :reader kind) (recur (past-annotations layout index) (conj words text))
        (contains? modifiers text) (recur (inc index) (conj words text))
        :else [index words]))))

(defn- within [owner own-name]
  (if owner (str owner "." own-name) own-name))

(defn- with-entry
  "An item starts at its annotations."
  [found {:keys [tokens]} {:keys [owner]} {:keys [start last-index words] own-name :name :as entry}]
  (update found :entries conj
          (merge {:name (within owner own-name)
                  :private? (contains? words "private")
                  :line (:line (nth tokens start))
                  :end-line (:line (nth tokens (min last-index (dec (count tokens)))))}
                 (select-keys entry [:kind :measure]))))

(defn- with-member
  "`names` are of its type, or of what it returns."
  [found layout {:keys [owner] :as context} {:keys [name-index names kind] own-name :name :as entry}]
  (let [reached (if (= :value kind) own-name (str own-name "()"))]
    (cond-> (-> found
                (update :declared conj name-index)
                (with-entry layout context entry))
      ;; An overloaded method goes by its first.
      (seq names) (update-in [:gives owner reached] #(or % (string/join "." names))))))

(defn- separated
  "[[start end]] of what commas part between `start` and `end`."
  [layout start end]
  (loop [start start
         found []]
    (if (>= start end)
      found
      (let [comma (stop-at layout start end #{","})]
        (recur (inc comma) (conj found [start comma]))))))

(defn- field-names
  "Of int width, height = 3;"
  [{:keys [tokens] :as layout} start end]
  (loop [index start
         found [start]]
    (let [comma (stop-at layout index end #{","})
          after (inc comma)]
      (cond
        (>= comma end) found
        ;; The comma of new HashMap<String, Cell>() parts no fields.
        (and (java-name (get tokens after)) (or (= after (dec end)) (mark? layout (inc after) #{"=" "," "["}))
             (= after (stop-at layout index after #{"<"})))
        (recur after (conj found after))
        :else (recur after found)))))

(declare read-members)

(defn- with-local-types
  "Those a method declares go by the type around it."
  [found {:keys [tokens] :as layout} open close context]
  (loop [index (inc open)
         found found]
    (let [[keyword-index] (past-modifiers layout index)]
      (cond
        (>= index close) found
        (and (contains? type-words (text-at layout keyword-index)) (= :special (:kind (nth tokens keyword-index)))
             (= :definition (:kind (get tokens (inc keyword-index)))))
        (let [end (inc (block-end layout (stop-at layout keyword-index close #{"{"})))]
          (recur end (read-members layout index end (assoc context :local? true) found)))
        :else (recur (inc index) found)))))

(defn- method-item
  [{:keys [tokens depths] :as layout} found context {:keys [name-index end words] :as item}]
  (let [parameters (stop-at layout name-index end #{"(" "{"})
        after (if (mark? layout parameters #{"("}) (inc (partner layout parameters)) parameters)
        open (stop-at layout after end #{"{" ";" "default"})
        body? (mark? layout open #{"{"})
        close (if (mark? layout open #{"default"}) (stop-at layout open end #{";"}) (block-end layout open))
        test? (boolean (some testing-annotations words))]
    [(inc close)
     (cond-> (with-member found layout context
               (cond-> (assoc item :kind (if test? :test :function) :last-index close)
                 (and body? (not test?))
                 (assoc :measure {:start (inc open) :end close :nesting (structure/brace-nesting tokens depths open close)})))
       body? (with-local-types layout open close context))]))

(defn- field-item [layout found context {:keys [name-index end] :as item}]
  (let [close (stop-at layout name-index end #{";"})]
    [(inc close)
     (reduce #(with-member %1 layout context (assoc item :name (text-at layout %2) :name-index %2 :kind :value :last-index close))
             found
             (field-names layout name-index close))]))

(defn- enum-constants
  "[found end], the end being where its other members start."
  [layout found context open close]
  (let [end (stop-at layout (inc open) close #{";"})]
    [(reduce (fn [found [start constant-end]]
               (let [name-index (past-annotations layout start)]
                 (cond-> found
                   (java-name (get (:tokens layout) name-index))
                   (with-member layout context {:start start :name (text-at layout name-index) :name-index name-index
                                                :kind :value :last-index (dec constant-end) :names [(:owner context)]}))))
             found
             (separated layout (inc open) end))
     (inc end)]))

(defn- record-parts [layout found context open]
  (let [close (partner layout open)]
    (loop [start (inc open)
           found found]
      (let [[names name-index] (type-at layout start)]
        (if (and name-index (< name-index close))
          (recur (inc (stop-at layout name-index close #{","}))
                 (with-member found layout context {:start start :name (text-at layout name-index) :name-index name-index
                                                    :kind :value :last-index name-index :names names}))
          found)))))

(defn- supertypes
  "Those named after extends and implements."
  [layout start end]
  (loop [index start
         super? false
         found []]
    (let [text (text-at layout index)]
      (cond
        (>= index end) found
        (contains? #{"extends" "implements"} text) (recur (inc index) true found)
        (= "permits" text) (recur (inc index) false found)
        (= "," text) (recur (inc index) super? found)
        :else (let [[names after] (type-at layout index)]
                (recur (max (inc index) (or after 0)) super?
                       (cond-> found (and super? (seq names)) (conj (string/join "." names)))))))))

(defn- type-item [layout found {:keys [owner] :as context} {:keys [keyword-index end] :as item}]
  (let [name-index (inc keyword-index)
        type-name (within owner (text-at layout name-index))
        inside (assoc context :owner type-name)
        head-start (past-type-arguments layout (inc name-index))
        open (stop-at layout head-start end #{"{" ";"})
        close (block-end layout open)
        found (-> found
                  (with-entry layout context (assoc item :name (text-at layout name-index) :kind :type :last-index close))
                  (update :types conj {:name type-name :start name-index :end close :supers (supertypes layout head-start open)}))
        found (cond-> found
                (mark? layout head-start #{"("}) (as-> found (record-parts layout found inside head-start)))
        [found start] (if (= "enum" (text-at layout keyword-index))
                        (enum-constants layout found inside open close)
                        [found (inc open)])]
    [(inc close) (read-members layout start close inside found)]))

(defn- member-item
  "A method, a constructor, or fields."
  [{:keys [tokens] :as layout} found {:keys [owner] :as context} {:keys [keyword-index end] :as item}]
  (let [after-parameters (past-type-arguments layout keyword-index)
        own-type? (and owner (= (text-at layout after-parameters) (peek (string/split owner #"\."))))
        [names name-index] (type-at layout after-parameters)]
    (cond
      (and own-type? (mark? layout (inc after-parameters) #{"(" "{"}))
      (method-item layout found context (assoc item :name "new" :name-index after-parameters))
      (or (nil? name-index) (>= name-index end) (nil? (java-name (get tokens name-index))))
      [(inc (stop-at layout keyword-index end #{";"})) found]
      (mark? layout (inc name-index) #{"("})
      (method-item layout found context (assoc item :name (text-at layout name-index) :name-index name-index :names names))
      :else (field-item layout found context (assoc item :name-index name-index :names names)))))

(defn- item-at
  "[next found]."
  [{:keys [tokens] :as layout} found context {:keys [keyword-index end] :as item}]
  (let [{:keys [kind text]} (get tokens keyword-index)
        type? (and (= :special kind) (contains? type-words text))]
    (cond
      (and type? (java-name (get tokens (inc keyword-index)))) (type-item layout found context item)
      (= "{" text) [(inc (block-end layout keyword-index)) (with-local-types found layout keyword-index (block-end layout keyword-index) context)]
      (nil? (:owner context)) [(inc (block-end layout (stop-at layout keyword-index end #{";" "{"}))) found]
      :else (member-item layout found context item))))

(defn- read-members
  "`context` holds the :owner whose members these are, and :local? within a
  method."
  [{:keys [tokens] :as layout} start end context found]
  (loop [index start
         found found]
    (cond
      (>= index end) found
      (mark? layout index #{";"}) (recur (inc index) found)
      :else
      (let [[keyword-index words] (past-modifiers layout index)
            known (count (:entries found))
            [after found] (item-at layout found context {:start index :keyword-index keyword-index :end end :words words})
            after (if (< (count tokens) after) end (max after (inc index)))]
        (recur after
               (cond-> found
                 (not (:local? context)) (update :fresh conj index)
                 (and (nil? (:owner context)) (< keyword-index end))
                 (update :forms conj {:start index :end (min after end) :head (text-at layout keyword-index)
                                      :name (:name (get (:entries found) known))})))))))

;; The names the code writes

(defn- brought-at
  "What an import or package statement names."
  [layout index]
  (let [static? (= "static" (text-at layout (inc index)))
        [names end] (chain-from layout (if static? (+ 2 index) (inc index)))]
    {:path (string/join "." names) :static? static? :all? (= "*" (text-at layout (inc end)))
     :line (:line (get (:tokens layout) index))}))

(defn- lambda-names
  "The untyped ones of (cell, side) -> ... at `open`."
  [{:keys [tokens] :as layout} open]
  (when (= "->" (text-at layout (inc (partner layout open))))
    (for [index (range (inc open) (partner layout open))
          :when (and (java-name (nth tokens index))
                     (mark? layout (dec index) #{"(" ","})
                     (mark? layout (inc index) #{")" ","}))]
      (text-at layout index))))

(defn- calls-from
  "[names end] for a chain going on through calls, as [\"Level\" \"generate()\"
  \"draw\"]."
  [layout names end]
  (loop [names names
         end end]
    (let [open (past-type-arguments layout end)]
      (if-not (mark? layout open #{"("})
        [names end]
        (let [after (inc (partner layout open))
              ;; As in new Ring<Cell>() {}.draw().
              after (if (mark? layout after #{"{"}) (inc (partner layout after)) after)
              names (conj (pop names) (str (peek names) "()"))
              [more more-end] (when (mark? layout after #{"."})
                                (chain-from layout (past-type-arguments layout (inc after))))]
          (if (seq more) (recur (into names more) more-end) [names after]))))))

(defn- expression-at
  "[names chain-end end], the first end being that of the names before any
  call. new Level() is [\"Level\" \"new()\"]."
  [layout index]
  (let [[names chain-end] (chain-from layout index)
        made? (and (= "new" (text-at layout (dec index))) (mark? layout (past-type-arguments layout chain-end) #{"("}))
        [names end] (if (seq names) (calls-from layout (cond-> names made? (conj "new")) chain-end) [names chain-end])]
    [names chain-end end]))

(defn- path-of
  "[path implied] for a chain of names, or nil. A variable's start is what
  it was declared as, which is so many names implied."
  [[head & more :as names] locals]
  (let [joined #(string/join "." %)]
    (cond
      (= "this" head) (when more [(joined more) 0])
      (= "super" head) (when more [(joined names) 0])
      (contains? locals head) (when-let [declared-as (get locals head)]
                                [(joined (cons declared-as more)) (count (java-parts declared-as))])
      (seq names) [(joined names) 0])))

(defn- value-path
  "What var is in var level = options.level();, given the index past its =,
  or nil."
  [layout index locals]
  (let [[names _chain-end end] (expression-at layout (cond-> index (= "new" (text-at layout index)) inc))]
    (when (contains? #{";" ")"} (text-at layout end))
      (first (path-of (cond-> names (= "new()" (peek names)) pop) locals)))))

(defn- locals-declared
  "[name-indexes type-path] when the chain at `index` declares variables, as
  int x = 1, y = 2 does."
  [{:keys [tokens] :as layout} index locals]
  (if (= "var" (text-at layout index))
    (when (java-name (get tokens (inc index)))
      [[(inc index)] (when (= "=" (text-at layout (+ 2 index))) (value-path layout (+ 3 index) locals))])
    (let [[names name-index] (type-at layout index)]
      (when (and name-index (java-name (get tokens name-index)))
        [(field-names layout name-index (stop-at layout name-index (count tokens) #{";" ")" "]" "}"}))
         (not-empty (string/join "." names))]))))

(defn- annotation-elements
  "The indexes of level and by in @Found(level = 0, by = \"\")."
  [{:keys [tokens] :as layout} index]
  (let [open (inc index)]
    (when (mark? layout open #{"("})
      (for [[start] (separated layout (inc open) (partner layout open))
            :when (and (java-name (get tokens start)) (= "=" (text-at layout (inc start))))]
        start))))

(defn- names-written
  "{:package :imports :written {[scope path implied] [uses line]}}."
  [{:keys [tokens] :as layout} {:keys [types declared fresh]}]
  (let [total (count tokens)
        type-at-index (into {} (map (juxt :start identity)) types)
        count-path (fn [written scope line [path implied]]
                     (update written [scope path implied]
                             (fn [[use-count first-line]] [(inc (or use-count 0)) (or first-line line)])))]
    (loop [index 0
           inside ()            ; the types around, the innermost first
           locals {}            ; {name type-path}, nil for one unknown
           declared (set declared)
           found {:imports [] :written {}}]
      (if (>= index total)
        found
        (let [{:keys [kind text line] :as token} (nth tokens index)
              inside (cond->> (drop-while #(< (:end %) index) inside)
                       (contains? type-at-index index) (cons (get type-at-index index)))
              scope (:name (first inside) "")
              locals (if (contains? fresh index) {} locals)
              previous (text-at layout (dec index))]
          (cond
            (and (= :special kind) (empty? inside) (contains? #{"import" "package" "module"} text))
            (let [end (stop-at layout index total #{";" "{"})]
              (recur (inc (block-end layout end)) inside locals declared
                     (case text
                       "import" (update found :imports conj (brought-at layout index))
                       "package" (assoc found :package (:path (brought-at layout index)))
                       found)))

            (= :reader kind)
            (let [annotation (subs text 1)
                  elements (annotation-elements layout index)
                  element-path (fn [element] [(str annotation "." (text-at layout element)) (count (java-parts annotation))])]
              (recur (inc index) inside locals (into declared elements)
                     (update found :written
                             #(reduce (fn [written element] (count-path written scope (:line (nth tokens element)) (element-path element)))
                                      (count-path % scope line [annotation 0])
                                      elements))))

            (= "(" text)
            (recur (inc index) inside (into locals (map #(vector % nil)) (lambda-names layout index)) declared found)

            (or (contains? #{"." "::"} previous) (contains? declared index) (= :definition kind)
                (not (or (java-name token) (= :keyword kind) (contains? #{"this" "super" "var"} text))))
            (recur (inc index) inside locals declared found)

            :else
            (let [[[name-index :as name-indexes] type-path] (locals-declared layout index locals)
                  member? (or (contains? declared name-index) (and name-index (= "(" (text-at layout (inc name-index)))))
                  [names chain-end end] (expression-at layout index)
                  lambda? (and (= "->" (text-at layout end)) (= 1 (count names)) (not (type-name? text)))
                  ;; Setting a name doesn't use it.
                  names (cond-> names (and (seq names) (= "=" (text-at layout end))) pop)
                  ;; Level.this.draw is a member of Level.
                  names (into (vec (take 1 names)) (remove #{"this" "super"}) (rest names))
                  ;; A variable by itself names nothing.
                  path (when-not (or lambda? (and (= 1 (count names)) (contains? locals (first names)))) (path-of names locals))]
              (recur (max (inc index) chain-end)
                     inside
                     (cond
                       lambda? (assoc locals text nil)
                       (and name-index (not member?)) (into locals (map #(vector (text-at layout %) type-path)) name-indexes)
                       :else locals)
                     (into declared name-indexes)
                     (cond-> found path (update :written count-path scope line path))))))))))

;; A file

(defn- without-hidden-fields
  "A page lists one definition of each name, which for int width and
  int width() is the method."
  [entries]
  (let [methods (into #{} (comp (filter #(= :function (:kind %))) (map :name)) entries)]
    (into [] (remove #(and (= :value (:kind %)) (contains? methods (:name %)))) entries)))

(defn- java-structure
  "With the names as :java-names."
  [tokens text-lines measuring]
  (let [layout (laid-out tokens)
        {:keys [entries forms types gives] :as items}
        (read-members layout 0 (count tokens) {} {:entries [] :forms [] :types [] :gives {} :declared [] :fresh #{}})
        {:keys [package imports written]} (names-written layout items)]
    {:definitions (mapv #(dissoc % :measure) (without-hidden-fields entries))
     :top-level-forms (mapv (fn [{:keys [start end head] form-name :name}]
                              (structure/form-span text-lines (:line (nth tokens start)) (:line (nth tokens (dec end))) head form-name))
                            forms)
     :measured (measured-entries complection-rules tokens measuring entries)
     :facts {:local-references {}
             :java-names {:package package
                          :imports imports
                          :supers (into {} (keep (fn [{:keys [supers] type-name :name}] (when (seq supers) [type-name supers]))) types)
                          :gives gives
                          ;; In the order of the code, so the link needs no
                          ;; sorting.
                          :written (->> (for [[[scope path implied] [use-count line]] written] [scope path use-count line implied])
                                        (sort-by (fn [[scope path _use-count line implied]] [line scope path implied]))
                                        vec)}}}))

(defn- opening-section
  "Up to Javadoc's first heading, sample, or @param, without its markup."
  [lines]
  (-> (string/join "\n" (take-while #(not (re-find #"^\s*(?:@[a-z]|<(?:h\d|pre)\b)" %)) lines))
      (string/replace #"\{@\w+\s+([^}]*)\}" "$1")
      ;; The <String> of a List is no markup.
      (string/replace #"</?[a-z][^>]*>" "")
      string/split-lines))

(defn- read-file [path text options]
  (structure/read-structured :java path text (assoc options
                                                    :joined-tokens without-wildcards
                                                    :doc-rules {:doc-lines opening-section
                                                                :preamble #"^(?:package|import)\b"
                                                                :first-speaks? true})
                             (constantly [])
                             java-structure))

(def adapter {:read read-file :link link/with-types})
