(ns codecloud.languages.python.read
  "Reads Python for its definitions, by indentation, and its imports."
  (:require [clojure.string :as string]
            [codecloud.languages.python.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure
             :refer [body-start bracket-depths closing? form-span head-index matching-close measured-entries
                     name-like? opening?]]))

(def ^:private complection-rules
  {:decisions #{"if" "elif" "for" "while" "except" "case"}
   :asynchronous-words #{"await"}
   :asynchronous-calls #{"create_task" "gather" "ensure_future" "run_in_executor" "run_coroutine_threadsafe"
                         "call_soon" "call_later" "Thread" "Process" "ThreadPoolExecutor"
                         "ProcessPoolExecutor" "submit"}
   :state-words #{"global" "nonlocal" "del"}
   :state-calls #{"setattr" "delattr"}})

;; Structure, by indentation

(defn- python-statements
  "[{:start :end :line :end-line :indent}], one for each logical line."
  [tokens depths]
  (let [statement (fn [start end]
                    {:start start
                     :end end
                     :line (:line (nth tokens start))
                     :end-line (:line (nth tokens (dec end)))
                     :indent (:column (nth tokens start))})]
    (if (empty? tokens)
      []
      (loop [index 1
             start 0
             found []]
        (if (>= index (count tokens))
          (conj found (statement start (count tokens)))
          (let [token (nth tokens index)
                previous (nth tokens (dec index))
                breaks? (and (zero? (nth depths index))
                             (not (:continues? token))
                             (not (closing? token))
                             (or (= ";" (:text previous))
                                 (and (> (:line token) (:line previous)) (not= "\\" (:text previous)))))]
            (if breaks?
              (recur (inc index) index (conj found (statement start index)))
              (recur (inc index) start found))))))))

(defn- block-end
  "Index of the last statement indented deeper, or `index` itself."
  [statements index]
  (let [indent (:indent (nth statements index))]
    (or (last (take-while #(> (:indent (nth statements %)) indent) (range (inc index) (count statements))))
        index)))

(defn- compound? [tokens {:keys [end]}]
  (= ":" (:text (nth tokens (dec end)))))

(defn- deepest-call [tokens depths level start end]
  (reduce max 0 (keep #(when (= "(" (:text (nth tokens %))) (+ level 1 (nth depths %)))
                      (range start end))))

(defn- python-nesting
  "Statements count one level below the one around them, and calls one
  below what encloses them."
  [tokens depths statements first-index last-index inline-start inline-end]
  (loop [index first-index
         open-indents []
         deepest (deepest-call tokens depths 0 inline-start inline-end)]
    (if (> index last-index)
      deepest
      (let [{:keys [indent start end] :as statement} (nth statements index)
            enclosing (vec (take-while #(< % indent) open-indents))
            level (inc (count enclosing))]
        (recur (inc index)
               (conj enclosing indent)
               (max deepest
                    (if (compound? tokens statement) level 0)
                    (deepest-call tokens depths level start end)))))))

(defn- decorator? [tokens {:keys [start]}]
  (let [{:keys [kind text]} (nth tokens start)]
    (and (= :reader kind) (string/starts-with? text "@"))))

(defn- decorated-line
  "The first of the decorators right above it."
  [tokens statements index]
  (let [{:keys [indent line]} (nth statements index)
        decorators (take-while #(and (decorator? tokens (nth statements %))
                                     (= indent (:indent (nth statements %))))
                               (range (dec index) -1 -1))]
    (if (seq decorators) (:line (nth statements (last decorators))) line)))

(def ^:private branch-words
  "Names defined in these blocks belong to the scope around."
  #{"if" "elif" "else" "try" "except" "finally"})

(defn- enclosing-blocks
  "[{:kind :name :indent}] for each statement, outermost first. Kinds are
  :type, :function, :branch, and :other."
  [tokens statements]
  (loop [remaining statements
         open-blocks []
         found []]
    (if-let [{:keys [start end indent] :as statement} (first remaining)]
      (let [enclosing (into [] (take-while #(< (:indent %) indent)) open-blocks)
            head-at (head-index tokens start end)
            {head-text :text} (nth tokens head-at)
            name-token (get tokens (inc head-at))
            block-kind (cond
                         (= "class" head-text) :type
                         (= "def" head-text) :function
                         (contains? branch-words head-text) :branch
                         :else :other)]
        (recur (rest remaining)
               (if (or (compound? tokens statement) (contains? #{:type :function} block-kind))
                 (conj enclosing (cond-> {:kind block-kind :indent indent}
                                   (contains? #{:type :function} block-kind) (assoc :name (:text name-token))))
                 enclosing)
               (conj found enclosing)))
      found)))

(defn- name-within [enclosing definition-name]
  (string/join "." (concat (keep :name enclosing) [definition-name])))

(defn- python-definition-entries
  "Methods take their class's name. Nested functions belong to the one around them."
  [tokens depths statements blocks]
  (into []
        (keep-indexed
         (fn [index {:keys [start end] :as statement}]
           (let [enclosing (nth blocks index)
                 head-at (head-index tokens start end)
                 head (nth tokens head-at)
                 name-token (get tokens (inc head-at))]
             (when (and (= :special (:kind head)) (contains? #{"def" "class"} (:text head)) (name-like? name-token)
                        (not-any? #(= :function (:kind %)) enclosing))
               (let [last-index (block-end statements index)
                     kind (if (= "class" (:text head)) :type :function)
                     inline-start (body-start tokens depths statement)]
                 {:name (name-within enclosing (:text name-token))
                  :kind kind
                  :private? (string/starts-with? (:text name-token) "_")
                  :line (decorated-line tokens statements index)
                  :end-line (:end-line (nth statements last-index))
                  :measure (when (= :function kind)
                             {:start inline-start
                              :end (:end (nth statements last-index))
                              :nesting (python-nesting tokens depths statements (inc index) last-index
                                                       inline-start end)})})))))
        statements))

(defn- module-statement-indexes [statements]
  (loop [index 0
         found []]
    (if (>= index (count statements))
      found
      (recur (inc (block-end statements index)) (conj found index)))))

(defn- target-names
  "As a, b, and rest of a, (b, *rest). self.x and x[0] name nothing."
  [tokens depths start end]
  (loop [index start
         found []]
    (if (>= index end)
      found
      (let [{:keys [text] :as token} (nth tokens index)
            previous (when (> index start) (nth tokens (dec index)))
            following (when (< (inc index) end) (nth tokens (inc index)))]
        (cond
          (and (opening? token) previous (or (name-like? previous) (closing? previous)))
          (recur (inc (matching-close tokens depths index)) found)
          (and (name-like? token) (not= :special (:kind token)) (not= "." (:text previous))
               (not (contains? #{"." "[" "("} (:text following))))
          (recur (inc index) (conj found text))
          :else (recur (inc index) found))))))

(defn- assigned-names
  "[[name kind]], for RATE = 250, RATE: int, and type aliases."
  [tokens depths {:keys [start end]}]
  (let [[{:keys [kind text] :as head} following after-following] (subvec tokens start (min end (+ 3 start)))
        equals (into []
                     (comp (filter #(= (nth depths start) (nth depths %)))
                           ;; The = after one is of a parameter.
                           (take-while #(not= "lambda" (:text (nth tokens %))))
                           (filter #(= "=" (:text (nth tokens %)))))
                     (range start end))]
    (cond
      (= :special kind) []
      (and (= "type" text) (name-like? following) (contains? #{"=" "["} (:text after-following))) [[(:text following) :type]]
      (and (name-like? head) (= ":" (:text following))) [[text :value]]
      :else (for [[target-start target-end] (map vector (cons start (map inc equals)) equals)
                  assigned (target-names tokens depths target-start target-end)]
              [assigned :value]))))

(defn- python-values
  "Of modules and classes, not of functions."
  [tokens depths statements blocks]
  (->> (map vector statements blocks)
       (filter (fn [[_statement enclosing]] (every? #(contains? #{:type :branch} (:kind %)) enclosing)))
       (mapcat (fn [[{:keys [line end-line] :as statement} enclosing]]
                 (for [[assigned kind] (assigned-names tokens depths statement)]
                   {:name (name-within enclosing assigned)
                    :kind kind
                    :private? (string/starts-with? assigned "_")
                    :line line
                    :end-line end-line})))
       structure/first-of-each-name))

(defn- python-forms [tokens statements text-lines]
  (loop [indexes (module-statement-indexes statements)
         pending-line nil
         found []]
    (if-let [index (first indexes)]
      (let [{:keys [start end line]} (nth statements index)
            head-at (head-index tokens start end)
            head (nth tokens head-at)
            named (get tokens (inc head-at))
            last-statement (nth statements (block-end statements index))]
        (if (decorator? tokens (nth statements index))
          (recur (rest indexes) (or pending-line line) found)
          (recur (rest indexes)
                 nil
                 (conj found (form-span text-lines (or pending-line line) (:end-line last-statement)
                                        (:text head)
                                        (when (and (contains? #{"def" "class"} (:text head)) (name-like? named))
                                          (:text named)))))))
      found)))

(defn- python-structure [tokens text-lines measuring]
  (let [depths (bracket-depths tokens)
        statements (python-statements tokens depths)
        blocks (enclosing-blocks tokens statements)
        entries (python-definition-entries tokens depths statements blocks)
        entry-names (into #{} (map :name) entries)
        values (remove #(contains? entry-names (:name %)) (python-values tokens depths statements blocks))]
    {:definitions (into (mapv #(dissoc % :measure) entries) values)
     :top-level-forms (python-forms tokens statements text-lines)
     :measured (measured-entries complection-rules tokens measuring entries)}))


;; Imports

(defn- statement-start? [tokens index]
  (let [previous (scanner/token-at tokens (dec index))
        current (scanner/token-at tokens index)]
    (or (nil? previous)
        (contains? #{";" ":"} (:text previous))
        (and (> (:line current) (:line previous)) (not= "\\" (:text previous))))))

(defn- statement-tokens
  "Runs on in open brackets and after a backslash."
  [tokens start]
  (loop [index start
         depth 0
         collected []]
    (let [{:keys [kind text line] :as token} (scanner/token-at tokens index)
          previous (peek collected)]
      (if (or (nil? token)
              (and previous
                   (zero? depth)
                   (or (= ";" text)
                       (and (> line (:line previous)) (not= "\\" (:text previous))))))
        collected
        (recur (inc index)
               (cond
                 (and (= :bracket kind) (contains? #{"(" "[" "{"} text)) (inc depth)
                 (and (= :bracket kind) (contains? #{")" "]" "}"} text)) (max 0 (dec depth))
                 :else depth)
               (conj collected token))))))

(defn- name-token? [{:keys [kind]}]
  (contains? #{:text :definition} kind))

(defn- dotted-name
  "[name rest], leading dots kept."
  [tokens]
  (loop [remaining tokens
         parts []]
    (let [{:keys [text] :as token} (first remaining)]
      (cond
        (and token (= "." text)) (recur (rest remaining) (conj parts "."))
        (and token (name-token? token) (re-matches #"[A-Za-z_][A-Za-z0-9_]*" text)
             (or (empty? parts) (= "." (peek parts))))
        (recur (rest remaining) (conj parts text))
        :else [(apply str parts) remaining]))))

(defn- aliased-names
  "[{:name :local}]."
  [tokens read-name]
  (loop [remaining (remove #(contains? #{"(" ")" "\\"} (:text %)) tokens)
         found []]
    (if (empty? remaining)
      found
      (let [[imported after-name] (read-name remaining)
            aliased? (= "as" (:text (first after-name)))
            local (if aliased? (:text (second after-name)) imported)
            after-alias (if aliased? (drop 2 after-name) after-name)
            after-comma (if (= "," (:text (first after-alias))) (rest after-alias) after-alias)]
        (if (or (string/blank? imported) (= after-comma remaining))
          found
          (recur after-comma (conj found {:name imported :local local})))))))

(defn- star-or-name [tokens]
  (if (= "*" (:text (first tokens)))
    ["*" (rest tokens)]
    (dotted-name tokens)))

(defn- import-statement [[head & body :as statement] line]
  (case (:text head)
    "import" (for [{imported :name local :local} (aliased-names body dotted-name)]
               {:specifier imported
                :kind :import
                :resolver :python
                :line line
                :end-line (:line (last statement))
                :binds [{:local local :name nil}]})
    "from" (let [[module after-module] (dotted-name body)]
             (when (and (seq module) (= "import" (:text (first after-module))))
               (let [names (aliased-names (rest after-module) star-or-name)]
                 [{:specifier module
                   :kind :import
                   :resolver :python
                   :line line
                   :end-line (:line (last statement))
                   :names (mapv :name names)
                   :binds (mapv (fn [{imported :name local :local}] {:local local :name imported}) names)}])))
    nil))

(defn- imports
  "Those within functions too."
  [tokens]
  (into []
        (comp (keep-indexed (fn [index {:keys [kind text]}]
                              (when (and (= :special kind)
                                         (contains? #{"import" "from"} text)
                                         (statement-start? tokens index))
                                index)))
              (mapcat (fn [index]
                        (import-statement (statement-tokens tokens index) (:line (nth tokens index))))))
        tokens))

(defn- read-python [path text options]
  (structure/read-structured :python path text (assoc options :doc-rules {:docstring? true})
                             (comp imports scanner/significant)
                             python-structure))

(def adapter
  {:read read-python
   :manifests resolve/manifests
   :index resolve/index
   :resolvers resolve/resolvers})
