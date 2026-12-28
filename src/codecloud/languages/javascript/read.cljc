(ns codecloud.languages.javascript.read
  "Reads JavaScript and TypeScript for their definitions, by their braces,
  and for their imports and exports."
  (:require [codecloud.languages.javascript.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure
             :refer [brace-nesting bracket-depths first-index head-index items matching-close
                     measured-entries name-like? opening? ranges-between starts-anew? statement-forms]]))

(def ^:private complection-rules
  {:decisions #{"if" "for" "while" "case" "catch"}
   :decision-operators #{"?"}
   :asynchronous-words #{"await"}
   :asynchronous-calls #{"then" "setTimeout" "setInterval" "requestAnimationFrame" "queueMicrotask"
                         "fetch" "Promise" "Promise.all" "Promise.race" "Promise.allSettled"
                         "Promise.any" "Worker" "postMessage"}
   :state-words #{"delete"}
   :state-calls #{"Object.assign" "Object.defineProperty" "Reflect.set" "Reflect.deleteProperty"}})

;; Structure, by braces

(defn- at-depth
  "The first index of `text` at `depth`."
  [tokens depths start end depth text]
  (some #(when (and (= text (:text (nth tokens %))) (= depth (nth depths %))) %) (range start end)))

(defn- member-name? [{:keys [text] :as token}]
  (or (name-like? token) (boolean (some->> text (re-matches #"#[A-Za-z_$][\w$]*")))))

(defn- past-type-parameters
  "Past <...>, as in run<T>()."
  [tokens index end]
  (if-not (= "<" (:text (get tokens index)))
    index
    (loop [position index
           open 0]
      (if (>= position end)
        index
        (let [{:keys [kind text]} (nth tokens position)
              marks (if (and (= :text kind) (not= "=>" text)) (frequencies text) {})
              still-open (+ open (- (get marks \< 0) (get marks \> 0)))]
          (if (pos? still-open) (recur (inc position) still-open) (inc position)))))))

(defn- function-body
  "[open close], or [nil start] for an arrow without braces. A return type
  in braces comes first."
  [tokens depths params-index end]
  (let [depth (nth depths params-index)
        after-params (inc (if (opening? (nth tokens params-index)) (matching-close tokens depths params-index) params-index))
        arrow (at-depth tokens depths after-params end depth "=>")
        brace (if arrow
                (when (= "{" (:text (get tokens (inc arrow)))) (inc arrow))
                (last (filter #(and (= "{" (:text (nth tokens %))) (= depth (nth depths %))) (range after-params end))))]
    (cond
      brace [brace (matching-close tokens depths brace)]
      arrow [nil (inc arrow)])))

(defn- private-name? [definition-name]
  (boolean (re-find #"(?:^|\.)[_#][^.]*$" definition-name)))

(defn- script-function [tokens depths params-index end function-name line]
  (when-let [[open close] (function-body tokens depths params-index end)]
    (let [[body-start body-end] (if open [(inc open) close] [close end])
          last-token (nth tokens (dec (if open (inc close) end)))]
      {:name function-name
       :kind :function
       :private? (private-name? function-name)
       :line line
       :end-line (:line last-token)
       :measure {:start body-start
                 :end body-end
                 :nesting (if open
                            (brace-nesting tokens depths open close)
                            (let [base (nth depths body-start)]
                              (inc (reduce max 0 (keep #(when (opening? (nth tokens %)) (- (nth depths %) base))
                                                       (range body-start body-end))))))}})))

(defn- function-parameters
  "The index of its parameters, or nil when `value` is no function."
  [tokens depths value end]
  (let [head-at (head-index tokens value end)
        params (past-type-parameters tokens head-at end)
        {:keys [text] :as token} (get tokens params)
        after-params (if (= "(" text) (inc (matching-close tokens depths params)) (inc params))]
    (cond
      (>= params end) nil
      (= "function" text) (first-index tokens params end #(= "(" (:text %)))
      (or (= "(" text) (name-like? token))
      (when (or (= "=>" (:text (get tokens after-params)))
                (and (= "(" text) (= ":" (:text (get tokens after-params)))
                     (at-depth tokens depths after-params end (nth depths params) "=>")))
        params))))

(defn- value-entry [tokens depths value end value-name line]
  (or (when-let [params (function-parameters tokens depths value end)]
        (script-function tokens depths params end value-name line))
      {:name value-name
       :kind :value
       :private? (private-name? value-name)
       :line line
       :end-line (:line (nth tokens (dec end)))}))

(def ^:private member-modifiers
  #{"static" "async" "get" "set" "public" "private" "protected" "readonly" "override" "abstract" "declare"
    "accessor" "*"})

(defn- member-name-index
  "Past decorators and modifiers. A modifier's word before ( or = is itself
  the name."
  [tokens depths start end]
  (loop [index start]
    (let [{:keys [kind text]} (get tokens index)
          following (get tokens (inc index))]
      (cond
        (>= index end) end
        (= :reader kind) (recur (if (= "(" (:text following)) (inc (matching-close tokens depths (inc index))) (inc index)))
        (and (contains? member-modifiers text)
             (or (= "*" text) (= "*" (:text following)) (= "[" (:text following)) (= :special (:kind following))
                 (member-name? following)))
        (recur (inc index))
        :else index))))

(defn- class-member
  "nil for a field without a function. A method without a body is marked
  :signature?."
  [tokens depths class-name [start end]]
  (let [name-at (member-name-index tokens depths start end)
        {:keys [text line] :as name-token} (when (< name-at end) (nth tokens name-at))
        after-name (past-type-parameters tokens (inc name-at) end)
        method? (= "(" (:text (get tokens after-name)))
        equals (when (and name-token (not method?)) (at-depth tokens depths after-name end (nth depths name-at) "="))
        params (cond
                 method? after-name
                 equals (function-parameters tokens depths (inc equals) end))]
    (when (and name-token params (or (member-name? name-token) (= :special (:kind name-token))))
      (let [member-name (str class-name "." text)]
        (or (script-function tokens depths params end member-name line)
            {:name member-name :kind :function :private? (private-name? member-name) :signature? true
             :line line :end-line (:line (nth tokens (dec end)))})))))

(defn- class-members
  "Leaves out the signatures of an overloaded method."
  [tokens depths open close class-name]
  (let [member-depth (inc (nth depths open))
        ends-member? (fn [index]
                       (and (contains? #{";" "}"} (:text (nth tokens index))) (= member-depth (nth depths index))))
        break? (fn [index]
                 (let [token (nth tokens index)
                       previous (nth tokens (dec index))
                       after-type? (and (= ">" (:text previous)) (> (:line token) (:line previous)))]
                   (and (= member-depth (nth depths index))
                        (not (:continues? token))
                        (not= ";" (:text token))
                        (or (starts-anew? previous token)
                            (and after-type? (member-name? token))
                            (and (ends-member? (dec index))
                                 (or (= "*" (:text token)) (not= :text (:kind token)) (member-name? token))
                                 (not (opening? token)))))))
        members (keep #(class-member tokens depths class-name %) (ranges-between (inc open) close break?))
        with-bodies (into #{} (comp (remove :signature?) (map :name)) members)]
    (into []
          (comp (remove #(and (:signature? %) (contains? with-bodies (:name %))))
                (map #(dissoc % :signature?)))
          members)))

(defn- comma-separated [tokens depths start end depth]
  (let [comma? (fn [index] (and (= "," (:text (nth tokens index))) (= depth (nth depths index))))]
    (into []
          (comp (map (fn [[part-start part-end]] [(if (comma? part-start) (inc part-start) part-start) part-end]))
                (filter (fn [[part-start part-end]] (< part-start part-end))))
          (ranges-between start end comma?))))

(defn- object-members
  "A name given for something defined elsewhere is no definition."
  [tokens depths open close]
  (into []
        (keep (fn [[start end]]
                (let [name-at (member-name-index tokens depths start end)
                      {:keys [text line] :as name-token} (when (< name-at end) (nth tokens name-at))
                      after-name (past-type-parameters tokens (inc name-at) end)
                      value (inc after-name)]
                  (when (and name-token (name-like? name-token) (< after-name end))
                    (case (:text (nth tokens after-name))
                      "(" (script-function tokens depths after-name end text line)
                      ":" (when-not (and (= end (inc value)) (name-like? (nth tokens value)))
                            (value-entry tokens depths value end text line))
                      nil)))))
        (comma-separated tokens depths (inc open) close (inc (nth depths open)))))

(defn- pattern-names
  "As a, c, and rest of { a, b: { c }, ...rest }."
  [tokens depths open]
  (let [object? (= "{" (:text (nth tokens open)))
        close (matching-close tokens depths open)]
    (into []
          (mapcat (fn [[start _end]]
                    (let [target (cond
                                   (= "..." (:text (nth tokens start))) (inc start)
                                   (and object? (= ":" (:text (get tokens (inc start))))) (+ 2 start)
                                   :else start)
                          token (get tokens target)]
                      (cond
                        (and token (opening? token)) (pattern-names tokens depths target)
                        (name-like? token) [token]
                        :else []))))
          (comma-separated tokens depths (inc open) close (inc (nth depths open))))))

(defn- class-entries [tokens depths head-at end class-name line]
  (let [open (first-index tokens (inc head-at) end #(and (= "{" (:text %)) (= :bracket (:kind %))))]
    (into [{:name class-name :kind :type :private? false :line line :end-line (:line (nth tokens (dec end)))}]
          (when open (class-members tokens depths open (matching-close tokens depths open) class-name)))))

(defn- loads-module?
  "As require(...) or await import(...), whose names are imports."
  [tokens value]
  (or (= "require" (:text (get tokens value)))
      (and (= "await" (:text (get tokens value))) (= "import" (:text (get tokens (inc value)))))))

(defn- declared-entries [tokens depths line [start end]]
  (let [name-token (nth tokens start)
        equals (at-depth tokens depths start end (nth depths start) "=")]
    (cond
      (name-like? name-token) [(if equals
                                 (value-entry tokens depths (inc equals) end (:text name-token) line)
                                 (value-entry tokens depths end end (:text name-token) line))]
      (and (opening? name-token) equals (not (loads-module? tokens (inc equals))))
      (mapv (fn [bound] {:name (:text bound) :kind :value :private? (private-name? (:text bound)) :line (:line bound)
                         :end-line (:line (nth tokens (dec end)))})
            (pattern-names tokens depths start))
      :else [])))

(defn- declarators
  "[[start end]]. Type arguments may hold commas too, so only one with a
  type or a value counts."
  [tokens depths start end]
  (let [depth (nth depths start)
        typed? (some? (at-depth tokens depths start end depth ":"))
        break? (fn [index]
                 (and (= "," (:text (nth tokens (dec index))))
                      (= depth (nth depths index))
                      (name-like? (nth tokens index))
                      (or (not typed?) (contains? #{"=" ":"} (:text (get tokens (inc index)))))))]
    (ranges-between start end break?)))

(defn- exported-entries
  "Assignments to exports.name, module.exports.name, and module.exports."
  [tokens depths head-at end line]
  (let [after-module (if (= "module" (:text (nth tokens head-at))) (+ 2 head-at) head-at)
        named? (= "." (:text (get tokens (inc after-module))))
        equals (if named? (+ 3 after-module) (inc after-module))
        value (inc equals)
        value-token (get tokens value)
        after-value (inc value)
        ;; A name defined elsewhere, or the blank exports a compiler writes
        ;; first.
        passed-on? (or (and (name-like? value-token)
                            (or (>= after-value end) (= ";" (:text (nth tokens after-value)))))
                       (some? (at-depth tokens depths value end (nth depths head-at) "=")))
        export-name (if named? (:text (get tokens (+ 2 after-module))) "module.exports")]
    (when (and (= "exports" (:text (get tokens after-module))) (= "=" (:text (get tokens equals))) (< value end))
      (cond
        (= "class" (:text value-token)) (class-entries tokens depths value end
                                                       (if (name-like? (get tokens (inc value)))
                                                         (:text (get tokens (inc value)))
                                                         export-name)
                                                       line)
        (and (not named?) (= "{" (:text value-token))) (object-members tokens depths value (matching-close tokens depths value))
        passed-on? nil
        named? [(value-entry tokens depths value end export-name line)]
        :else (when-let [params (function-parameters tokens depths value end)]
                [(script-function tokens depths params end export-name line)])))))

(defn- script-item-entries [tokens depths [start end]]
  (let [head-at (head-index tokens start end)
        head (nth tokens head-at)
        following (get tokens (inc head-at))
        line (:line (nth tokens start))
        default? (boolean (some #(= "default" (:text (nth tokens %))) (range start head-at)))
        type-entry (fn [name-token]
                     (when (name-like? name-token)
                       [{:name (:text name-token) :kind :type :private? false :line line
                         :end-line (:line (nth tokens (dec end)))}]))]
    (case (:text head)
      "function" (let [name-token (get tokens (if (= "*" (:text following)) (+ 2 head-at) (inc head-at)))
                       params (first-index tokens head-at end #(= "(" (:text %)))
                       function-name (cond
                                       (or (name-like? name-token) (= :special (:kind name-token))) (:text name-token)
                                       default? "default")]
                   (when (and function-name params)
                     (some-> (script-function tokens depths params end function-name line) vector)))
      "class" (when-let [class-name (cond (name-like? following) (:text following) default? "default")]
                (class-entries tokens depths head-at end class-name line))
      ("const" "let" "var") (cond
                              (= "enum" (:text following)) (type-entry (get tokens (+ 2 head-at)))
                              (< (inc head-at) end) (into [] (mapcat #(declared-entries tokens depths line %))
                                                          (declarators tokens depths (inc head-at) end)))
      ("interface" "type" "enum" "namespace") (type-entry following)
      ("module" "exports") (exported-entries tokens depths head-at end line)
      (when (and default? (not (and (name-like? head) (or (>= (inc head-at) end) (= ";" (:text following))))))
        [(value-entry tokens depths head-at end "default" line)]))))

(defn- default-name
  "What the statement exports as the default, when it has a name of its own."
  [tokens [start end] entries]
  (let [head-at (head-index tokens start end)
        value (if (= "module" (:text (nth tokens head-at))) (+ 4 head-at) head-at)
        default? (or (and (= "module" (:text (nth tokens head-at)))
                          (= ["." "exports" "="] (map :text (subvec tokens (inc head-at) (min end value)))))
                     (some #(= "default" (:text (nth tokens %))) (range start head-at)))
        value-token (when default? (get tokens value))]
    (cond
      (not default?) nil
      (and (name-like? value-token) (or (= end (inc value)) (= ";" (:text (get tokens (inc value)))))) (:text value-token)
      (contains? #{"function" "class"} (:text value-token)) (:name (first entries)))))

(defn script-structure [tokens text-lines measuring]
  (let [depths (bracket-depths tokens)
        statement-ranges (items tokens depths)
        entries-by-statement (mapv #(script-item-entries tokens depths %) statement-ranges)
        entries (into [] cat entries-by-statement)
        exported (some (fn [[statement-range entries]] (default-name tokens statement-range entries))
                       (map vector statement-ranges entries-by-statement))]
    {:definitions (mapv #(dissoc % :measure) entries)
     :top-level-forms (statement-forms tokens text-lines entries #(head-index tokens %1 %2) statement-ranges)
     :measured (measured-entries complection-rules tokens measuring entries)
     :facts (if exported {:default-name exported} {})}))


;; Imports

(defn- specifier-token?
  "Not a template or a regular expression."
  [token]
  (and (= :string (:kind token)) (re-find #"^['\"]" (:text token))))

(defn- name-token? [token]
  (and token (not (contains? #{:bracket :string :number} (:kind token)))
       (re-matches #"[A-Za-z_$][A-Za-z0-9_$]*" (:text token))))

(defn- from-clause
  "The index of the module string, or nil."
  [tokens start]
  (let [longest-clause 400]
    (loop [index start]
      (let [token (scanner/token-at tokens index)]
        (cond
          (or (nil? token) (> (- index start) longest-clause) (= ";" (:text token))) nil
          (and (= "from" (:text token)) (specifier-token? (scanner/token-at tokens (inc index)))) (inc index)
          (and (> index start) (= :special (:kind token)) (contains? #{"import" "export"} (:text token))) nil
          :else (recur (inc index)))))))

(defn- braced-bindings
  "[{:local :name}] of {a, b as c, type d}."
  [tokens]
  (loop [remaining tokens
         found []]
    (let [[first-token second-token third-token] remaining]
      (cond
        (or (nil? first-token) (= "}" (:text first-token))) found
        (= "," (:text first-token)) (recur (rest remaining) found)
        (and (= "type" (:text first-token)) (name-token? second-token) (not= "as" (:text second-token)))
        (recur (rest remaining) found)
        (and (name-token? first-token) (= "as" (:text second-token)) (name-token? third-token))
        (recur (drop 3 remaining) (conj found {:local (:text third-token) :name (:text first-token)}))
        (name-token? first-token) (recur (rest remaining) (conj found {:local (:text first-token) :name (:text first-token)}))
        :else (recur (rest remaining) found)))))

(defn- import-bindings
  "`clause` is what stands between import and from."
  [clause]
  (let [clause (if (= "type" (:text (first clause))) (rest clause) clause)]
    (loop [remaining clause
           found []]
      (let [[first-token second-token third-token] remaining]
        (cond
          (nil? first-token) found
          (= "," (:text first-token)) (recur (rest remaining) found)
          (and (= "*" (:text first-token)) (= "as" (:text second-token)) (name-token? third-token))
          (recur (drop 3 remaining) (conj found {:local (:text third-token) :name nil}))
          (= "{" (:text first-token))
          (into found (braced-bindings (rest remaining)))
          (name-token? first-token) (recur (rest remaining) (conj found {:local (:text first-token) :name "default"}))
          :else found)))))

(defn- required-bindings
  "As x in const x = require(...), or a and c in const {a, b: c} = require(...)."
  [tokens require-index]
  (let [equals (scanner/token-at tokens (dec require-index))
        before (scanner/token-at tokens (- require-index 2))]
    (cond
      (not= "=" (:text equals)) []
      (name-token? before) [{:local (:text before) :name nil}]
      (= "}" (:text before))
      (let [opening (some #(when (= "{" (:text (nth tokens %))) %) (range (- require-index 3) -1 -1))]
        (if opening
          (loop [remaining (subvec tokens (inc opening) (- require-index 2))
                 found []]
            (let [[first-token second-token third-token] remaining]
              (cond
                (nil? first-token) found
                (and (name-token? first-token) (= ":" (:text second-token)) (name-token? third-token))
                (recur (drop 3 remaining) (conj found {:local (:text third-token) :name (:text first-token)}))
                (name-token? first-token)
                (recur (rest remaining) (conj found {:local (:text first-token) :name (:text first-token)}))
                :else (recur (rest remaining) found))))
          []))
      :else [])))

(defn- import-at [tokens index]
  (let [{:keys [kind text line]} (nth tokens index)
        following (scanner/token-at tokens (inc index))
        module (fn [specifier-index binds]
                 {:specifier (scanner/unquoted (:text (nth tokens specifier-index)))
                  :kind :import
                  :resolver :javascript
                  :line line
                  :end-line (:line (nth tokens specifier-index))
                  :binds binds})]
    (cond
      (and (= :special kind) (= "import" text))
      (cond
        (specifier-token? following) (module (inc index) [])
        (and (= "(" (:text following)) (specifier-token? (scanner/token-at tokens (+ 2 index))))
        (module (+ 2 index) [])
        :else (when-let [specifier-index (from-clause tokens (inc index))]
                (module specifier-index (import-bindings (subvec tokens (inc index) (dec specifier-index))))))

      (and (= :special kind) (= "export" text)
           (contains? #{"{" "*" "type"} (:text following)))
      (when-let [specifier-index (from-clause tokens (inc index))]
        (let [clause (subvec tokens (inc index) (dec specifier-index))]
          (assoc (module specifier-index (mapv #(assoc % :passed-on? true) (import-bindings clause)))
                 :brings-all? (= ["*"] (map :text clause)))))

      (and (= "require" text)
           (not= "." (:text (scanner/token-at tokens (dec index))))
           (= "(" (:text following))
           (specifier-token? (scanner/token-at tokens (+ 2 index))))
      (module (+ 2 index) (required-bindings tokens index)))))

(defn imports [tokens]
  (into [] (keep #(import-at tokens %)) (range (count tokens))))

(defn read-script [language-id path text options]
  (structure/read-structured language-id path text options
                             (comp imports scanner/significant)
                             script-structure))

(def adapter
  {:read (partial read-script :javascript)
   :manifests resolve/manifests
   :index resolve/index
   :resolvers resolve/resolvers})
