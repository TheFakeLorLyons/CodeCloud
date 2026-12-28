(ns codecloud.languages.r.read
  "Reads R for its definitions, the files it sources, and the packages it attaches."
  (:require [clojure.string :as string]
            [codecloud.languages.r.link :as link]
            [codecloud.languages.r.names :as names]
            [codecloud.languages.r.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure
             :refer [closing? measured-entries opening?]]))

(def ^:private complection-rules
  {:decisions #{"if" "for" "while" "repeat" "switch"}
   :asynchronous-operators #{"%...>%" "%...!%"}
   :asynchronous-calls #{"future" "future_lapply" "future_map" "future_promise" "promise" "mclapply" "parLapply"
                         "makeCluster" "clusterApply"}
   :state-words #{"<<-" "->>"}
   :state-calls #{"assign" "attach" "detach" "rm" "setwd" "set.seed" "options" "Sys.setenv" "Sys.setlocale"
                  "makeActiveBinding" "lockBinding" "unlockBinding"}})

;; Statements

(def ^:private operators
  "These carry a statement onto the next line."
  #{"+" "-" "*" "/" "^" "**" "<" ">" "<=" ">=" "==" "!=" "!" "&" "&&" "|" "||" "|>" "~" "?" ":" "::" ":::" ":="
    "=" "<-" "<<-" "->" "->>" "$" "@" "\\" ","})

(defn- carries-on? [{:keys [kind text]}]
  (case kind
    :text (or (contains? operators text) (string/starts-with? text "%"))
    :special (contains? #{"else" "repeat" "in" "function"} text)
    false))

(defn- header?
  "A body may start on the line after its bracket."
  [{:keys [kind text]}]
  (or (and (= :special kind) (contains? #{"if" "while" "for" "function"} text))
      (and (= :text kind) (= "\\" text))))

(defn- laid-out
  "By token index: :holders, the bracket open around it; :starts, whether
  it begins a statement; and :closes, a bracket's partner."
  [tokens]
  (loop [index 0
         open []
         after-header? false
         holders (transient [])
         starts (transient [])
         closes (transient {})]
    (if (= index (count tokens))
      {:holders (persistent! holders) :starts (persistent! starts) :closes (persistent! closes)}
      (let [{:keys [text line continues?] :as token} (nth tokens index)
            previous (when (pos? index) (nth tokens (dec index)))
            opener (peek open)
            closes? (closing? token)
            start? (and (not closes?)
                        (not continues?)
                        (or (nil? opener) (= "{" (:text (nth tokens opener))))
                        (or (nil? previous)
                            (= opener (dec index))
                            (= ";" (:text previous))
                            (and (> line (:line previous)) (not after-header?) (not (carries-on? previous)) (not= "else" text))))
            around (if (and closes? opener) (pop open) open)]
        (recur (inc index)
               (if (opening? token) (conj open index) around)
               (boolean (and closes? opener (= ")" text) (pos? opener) (header? (nth tokens (dec opener)))))
               (conj! holders (peek around))
               (conj! starts start?)
               (if (and closes? opener) (assoc! closes opener index) closes))))))

(defn- expression-end
  "Ends at a comma, a closing bracket, or the next statement."
  [tokens {:keys [starts closes]} start]
  (loop [index start]
    (let [{:keys [text] :as token} (get tokens index)]
      (cond
        (nil? token) (count tokens)
        (or (closing? token) (contains? #{"," ";"} text) (and (> index start) (nth starts index))) index
        (opening? token) (recur (inc (get closes index (count tokens))))
        :else (recur (inc index))))))

(defn- arguments
  "[{:name :start :end}], :name nil for one given by place."
  [tokens {:keys [closes] :as layout} open]
  (let [close (get closes open (count tokens))]
    (loop [start (inc open)
           found []]
      (if (>= start close)
        found
        (let [named? (= "=" (:text (get tokens (inc start))))
              {:keys [kind text] :as token} (nth tokens start)
              value-start (if named? (+ 2 start) start)
              end (expression-end tokens layout value-start)]
          (recur (inc (max start end))
                 (conj found {:name (when named? (or (names/r-name token) (when (= :string kind) (scanner/unquoted text))))
                              :start value-start
                              :end end})))))))

(defn- called-at
  "{:name :open}, the package left out, or nil."
  [tokens index]
  (let [name-index (if (contains? #{"::" ":::"} (:text (get tokens (inc index)))) (+ 2 index) index)
        {:keys [kind text]} (get tokens name-index)]
    (when (and (contains? #{:text :definition :special} kind) (= "(" (:text (get tokens (inc name-index)))))
      {:name text :open (inc name-index)})))

(defn- string-at [tokens index]
  (let [{:keys [kind text]} (get tokens index)]
    (when (= :string kind) (scanner/unquoted text))))

;; Functions, and the names that stay inside them

(defn- function-at
  "{:start :open :body :end}, or nil."
  [tokens {:keys [closes] :as layout} index]
  (let [{:keys [kind text]} (get tokens index)
        open (inc index)]
    (when (and (or (= "\\" text) (and (= :special kind) (= "function" text))) (contains? closes open))
      (let [body (inc (get closes open))]
        {:start index :open open :body body :end (expression-end tokens layout body)}))))

(def ^:private enclosing-calls
  "Their blocks keep the names they assign. Those that render or test, as
  tar_test, are told by their names."
  #{"local" "it" "describe" "evalq" "with" "within" "quote" "bquote" "expression" "substitute" "future"
    "reactive" "eventReactive" "observe" "observeEvent" "isolate"})

(defn- block-at
  "{:start :end}, or nil."
  [tokens {:keys [holders closes]} index]
  (when (= "{" (:text (nth tokens index)))
    (let [caller (:text (get tokens (dec (or (nth holders index) 0))))]
      (when (and (nth holders index) caller (or (contains? enclosing-calls caller) (re-find #"^render[A-Z]|[Tt]est" caller)))
        {:start index :end (get closes index (count tokens))}))))

(defn- parameters [tokens {:keys [holders closes]} open]
  (keep (fn [index]
          (when (and (= open (nth holders index)) (or (= open (dec index)) (= "," (:text (nth tokens (dec index))))))
            (names/r-name (nth tokens index))))
        (range (inc open) (get closes open))))

(defn- frames-over
  "The functions and blocks that keep names, each with its :parent, and
  :frame-at, the innermost around each token."
  [tokens layout]
  (loop [index 0
         open []
         frames []
         frame-at (transient [])]
    (if (= index (count tokens))
      {:frames frames :frame-at (persistent! frame-at)}
      (let [open (loop [open open] (if (and (seq open) (<= (:end (nth frames (peek open))) index)) (recur (pop open)) open))
            {:keys [kind]} (nth tokens index)
            written-function (when (contains? #{:special :text} kind) (function-at tokens layout index))
            frame (or written-function (when (= :bracket kind) (block-at tokens layout index)))
            open (if frame (conj open (count frames)) open)]
        (recur (inc index)
               open
               (cond-> frames
                 frame (conj (assoc frame
                                    :function? (some? written-function)
                                    :parent (peek (pop open)))))
               (conj! frame-at (peek open)))))))

(def ^:private assigning #{"<-" "<<-" "="})

(defn- assignments
  "[{:target :value :name :outer?}], :outer? for <<- in a function."
  [tokens {:keys [holders starts]}]
  (let [name-at (fn [index]
                  (let [token (get tokens index)]
                    (or (names/r-name token) (string-at tokens index))))
        in-statement? (fn [index] (let [holder (nth holders index)] (or (nil? holder) (= "{" (:text (nth tokens holder))))))]
    (into []
          (keep (fn [index]
                  (let [{:keys [kind text]} (nth tokens index)
                        before (:text (get tokens (- index 2)))]
                    (when (= :text kind)
                      (cond
                        (and (contains? assigning text) (pos? index))
                        (when-let [assigned (name-at (dec index))]
                          (when (and (or (nth starts (dec index)) (not (contains? #{"$" "@" "::" ":::"} before)))
                                     (or (not= "=" text) (in-statement? index)))
                            {:target (dec index) :value (inc index) :name assigned :outer? (= "<<-" text)}))
                        (contains? #{"->" "->>"} text)
                        (when-let [assigned (name-at (inc index))]
                          (when-not (contains? #{"$" "@" "[" "("} (:text (get tokens (+ 2 index))))
                            {:target (inc index) :value nil :name assigned :outer? (= "->>" text)})))))))
          (range (count tokens)))))

(defn- function-frame
  "The function around, or else the block, as an index of `frames`."
  [{:keys [frames frame-at]} index]
  (let [innermost (nth frame-at index)]
    (loop [frame innermost]
      (cond
        (nil? frame) innermost
        (:function? (nth frames frame)) frame
        :else (recur (:parent (nth frames frame)))))))

(defn- may-call?
  "Not a number, nor what a function of the same name returns."
  [tokens start written]
  (and (some? start)
       (not (contains? #{:number :string :constant} (:kind (get tokens start))))
       (not= written (:name (called-at tokens start)))))

(defn- local-names
  "{frame {name {:from :callable?}}}, nil being the file. :from is where
  the name gets its value."
  [tokens {:keys [holders] :as layout} {:keys [frames] :as framed} assigned]
  (let [kept (fn [found frame written from callable?]
               (update-in found [frame written] #(-> (or % {:from from}) (update :callable? (fn [known?] (or known? callable?))))))
        from-parameters (reduce (fn [found index]
                                  (let [{:keys [open]} (nth frames index)]
                                    (reduce #(kept %1 index %2 0 true) found (when open (parameters tokens layout open)))))
                                {}
                                (range (count frames)))
        from-assignments (reduce (fn [found {:keys [target value outer?] written :name}]
                                   (let [frame (function-frame framed target)]
                                     (if (or (nil? frame) outer?)
                                       found
                                       (kept found frame written
                                             (if value (expression-end tokens layout value) target)
                                             (may-call? tokens value written)))))
                                 from-parameters
                                 assigned)]
    (reduce (fn [found index]
              (let [opener (nth holders index)]
                (if (and (= "in" (:text (nth tokens index))) (= :special (:kind (nth tokens index)))
                         opener (= opener (- index 2)) (= "for" (:text (get tokens (dec opener)))))
                  (if-let [written (names/r-name (nth tokens (dec index)))]
                    (kept found (function-frame framed index) written (dec index) false)
                    found)
                  found)))
            from-assignments
            (range (count tokens)))))

(defn- local?
  "Looking for a function to call, R passes over other values. Until a name
  gets its value, it means the one outside."
  [tokens {:keys [frames frame-at] :as framed} locals index written]
  (let [called? (= "(" (:text (get tokens (inc index))))
        own-frame (function-frame framed index)
        kept? (fn [frame]
                (when-let [{:keys [from callable?]} (get-in locals [frame written])]
                  (and (or callable? (not called?))
                       (or (not= frame own-frame) (>= index from)))))]
    (loop [frame (nth frame-at index)]
      (cond
        (kept? frame) true
        (nil? frame) false
        :else (recur (:parent (nth frames frame)))))))

;; Definitions

(defn- measure-of
  "The body without its braces."
  [tokens {:keys [closes depths]} {:keys [body end]}]
  (let [braced? (and (= "{" (:text (get tokens body))) (= end (inc (get closes body end))))
        [start end] (if braced? [(inc body) (dec end)] [body end])
        base (if braced? (nth depths body) (dec (nth depths (min body (dec (count tokens))))))]
    {:start start
     :end end
     :nesting (reduce max 0 (keep #(let [{:keys [kind text]} (nth tokens %)]
                                     (when (and (= :bracket kind) (contains? #{"(" "{"} text)) (- (nth depths %) base)))
                                  (range start end)))}))

(defn- entry [tokens layout {:keys [target start end] written :name}]
  (let [written-function (function-at tokens layout start)]
    (cond-> {:name written
             :kind (if written-function :function :value)
             :private? (string/starts-with? written ".")
             :line (:line (nth tokens target))
             :end-line (:line (nth tokens (max target (dec end))))}
      written-function (assoc :measure (measure-of tokens layout written-function)))))

(def ^:private class-makers
  "The arguments that list a class's members, or :all for each named one."
  {"R6Class" #{"public" "private" "active"}
   "setRefClass" #{"fields" "methods"}
   "new_class" #{"properties"}
   "setClass" #{}
   "ggproto" :all})

(defn- member-entries
  "Named as Level$draw."
  [tokens layout class-name hidden? listed]
  (for [{member :name :keys [start end]} listed
        :when member]
    (cond-> (entry tokens layout {:name (str class-name "$" member) :target (- start 2) :start start :end end})
      hidden? (assoc :private? true))))

(defn- class-members [tokens layout class-name {maker :name :keys [open]}]
  (let [listing (get class-makers maker)
        given (arguments tokens layout open)]
    (if (= :all listing)
      (member-entries tokens layout class-name false given)
      (mapcat (fn [{argument-name :name :keys [start]}]
                (when-let [{list-open :open} (when (contains? listing argument-name) (called-at tokens start))]
                  (member-entries tokens layout class-name (= "private" argument-name) (arguments tokens layout list-open))))
              given))))

(defn- assigned-entries [tokens layout {:keys [target value] written :name}]
  (let [value-start (loop [start (or value target)]
                      ;; low <- high <- 3 gives low the value of high.
                      (if (and value (contains? assigning (:text (get tokens (inc start))))) (recur (+ 2 start)) start))
        end (expression-end tokens layout value-start)
        {maker :name :as made} (when value (called-at tokens value-start))
        defined (entry tokens layout {:name written :target target :start value-start :end end})]
    (if (contains? class-makers maker)
      (cons (assoc defined :kind :type) (class-members tokens layout written made))
      [(if value defined (dissoc (assoc defined :kind :value) :measure))])))

(defn- called-entries
  "From setGeneric, setMethod, assign, and classes whose maker isn't kept."
  [tokens layout index]
  (let [{called :name :keys [open] :as call} (called-at tokens index)
        end (when call (inc (get (:closes layout) open (dec (count tokens)))))
        given (when (contains? #{"setGeneric" "setMethod" "assign" "setClass" "setRefClass" "methods"} called)
                (arguments tokens layout open))
        named (fn [argument] (string-at tokens (:start argument)))
        whole (fn [written kind start]
                (assoc (entry tokens layout {:name written :target index :start (or start index) :end end}) :kind kind))
        last-function (some #(when (function-at tokens layout (:start %)) (:start %)) (reverse given))
        first-name (named (first given))]
    (cond
      (= "methods" called) (let [owner (names/r-name (get tokens (- index 2)))]
                             (when (and owner (= "$" (:text (get tokens (dec index)))))
                               (member-entries tokens layout owner false given)))
      (nil? first-name) nil
      (= "setGeneric" called) [(whole first-name :function last-function)]
      (= "setMethod" called) (let [{:keys [start end]} (second given)
                                   classes (keep #(string-at tokens %) (range (or start 0) (or end 0)))]
                               [(whole (string/join "," (cons first-name classes)) :function last-function)])
      (= "assign" called) [(whole first-name (if last-function :function :value) last-function)]
      (contains? class-makers called) (cons (whole first-name :type nil) (class-members tokens layout first-name call)))))

(defn- definition-entries [tokens layout framed assigned]
  (let [outside? (fn [index] (nil? (function-frame framed index)))
        makes? (fn [index]
                 (let [previous-text (:text (get tokens (dec index)))]
                   (not (or (contains? assigning previous-text) (contains? #{"::" ":::"} previous-text)))))]
    (->> (concat (mapcat #(assigned-entries tokens layout %) (filter #(outside? (:target %)) assigned))
                 (mapcat #(called-entries tokens layout %)
                         (filter #(and (outside? %) (makes? %)) (range (count tokens)))))
         (sort-by :line)
         structure/first-of-each-name)))

;; What a script loads

(def ^:private attaching-calls
  #{"library" "require" "requireNamespace" "loadNamespace" "attachNamespace" "p_load"})

(def ^:private listing-calls #{"list.files" "dir" "dir_ls"})

(defn- given
  "By name, else the first by place."
  [call-arguments argument-name]
  (or (some #(when (= argument-name (:name %)) %) call-arguments)
      (some #(when-not (:name %) %) call-arguments)))

(defn- written-path
  "A string, or file.path(root, \"R\") without its root. nil when only
  running it would tell."
  [tokens layout {:keys [start end]}]
  (when start
    (let [{called :name :keys [open]} (called-at tokens start)
          separator (get {"file.path" "/" "here" "/" "path" "/" "paste0" ""} called)]
      (if separator
        (let [parts (map #(when (= (:end %) (inc (:start %))) (string-at tokens (:start %)))
                         (remove :name (arguments tokens layout open)))]
          (not-empty (string/replace (string/join separator (reverse (take-while some? (reverse parts)))) #"^/+" "")))
        (when (= end (inc start)) (not-empty (string-at tokens start)))))))

(defn- called-imports
  "[[index import]]."
  [tokens layout index {called :name :keys [open]}]
  (let [line (:line (nth tokens index))
        call-arguments (arguments tokens layout open)
        by-variable? (some #(= "character.only" (:name %)) call-arguments)]
    (cond
      (contains? #{"source" "sys.source"} called)
      (when-let [specifier (written-path tokens layout (given call-arguments "file"))]
        [[index {:specifier specifier :resolver :r-source :kind :source :brings-all? true :line line}]])
      ;; A targets pipeline runs the scripts of its R folder unless it says
      ;; otherwise.
      (= "tar_source" called)
      (when-let [specifier (if (seq call-arguments) (written-path tokens layout (given call-arguments "files")) "R")]
        [[index {:specifier specifier :folder? (not (re-find #"(?i)\.r$" specifier)) :resolver :r-source :kind :source
                 :brings-all? true :drop-unresolved? true :line line}]])
      (contains? attaching-calls called)
      (for [{:keys [start] argument-name :name} (if (= "p_load" called) call-arguments [(given call-arguments "package")])
            :let [package-name (or (string-at tokens start) (when-not by-variable? (names/r-name (get tokens start))))]
            :when (and package-name (contains? #{nil "package"} argument-name))]
        [index {:specifier package-name :resolver :shared-names :kind :import :line line}]))))

(defn- folder-imports
  "[[index import]] for folders whose scripts are listed, then sourced."
  [tokens layout listing-indexes]
  (let [sourced-by-value? (fn [index]
                            (and (= "source" (:text (nth tokens index)))
                                 (not (contains? #{"$" "@"} (:text (get tokens (dec index)))))
                                 (not= "=" (:text (get tokens (inc index))))
                                 (let [{:keys [open]} (called-at tokens index)]
                                   (or (nil? open)
                                       (nil? (written-path tokens layout (given (arguments tokens layout open) "file")))))))]
    (when (and (seq listing-indexes) (some sourced-by-value? (range (count tokens))))
      (for [index listing-indexes
            :let [folder (written-path tokens layout (given (arguments tokens layout (:open (called-at tokens index))) "path"))]
            :when folder]
        [index {:specifier folder :folder? true :resolver :r-source :kind :source :brings-all? true :drop-unresolved? true
                :line (:line (nth tokens index))}]))))

(defn- qualified-imports
  "[[index import]], one for each package written as stats::sd."
  [tokens]
  (let [named (for [index (range 1 (dec (count tokens)))
                    :when (contains? #{"::" ":::"} (:text (nth tokens index)))
                    :let [package-name (names/r-name (nth tokens (dec index)))
                          reached (names/r-name (nth tokens (inc index)))]
                    :when (and package-name reached)]
                {:index (dec index) :package package-name :reached reached})]
    (for [[package-name uses] (group-by :package named)
          :let [{:keys [index]} (first uses)]]
      [index {:specifier package-name :qualified? true :resolver :shared-names :kind :import :line (:line (nth tokens index))
              :binds (vec (for [[reached use-count] (sort (frequencies (map :reached uses)))]
                            {:local (str package-name "::" reached) :name reached :uses {nil use-count}}))}])))

(defn- roxygen-imports
  "From #' @import and @importFrom."
  [all-tokens]
  (for [{:keys [kind text line]} all-tokens
        :when (= :comment kind)
        :let [[_ tag written] (re-find #"^#+'\s*@(import|importFrom)\s+(.+?)\s*$" text)
              words (when tag (string/split written #"\s+"))]
        [package-name taken] (if (= "importFrom" tag) [[(first words) (rest words)]] (map vector words))]
    {:specifier package-name :resolver :shared-names :kind :import :line line
     :binds (mapv (fn [written-name]
                    (let [bare (string/replace written-name #"^[`\"']|[`\"']$" "")] {:local bare :name bare :uses {}}))
                  taken)}))

(defn- imports-in
  "In loading order. `all-tokens` include comments."
  [all-tokens]
  (let [tokens (scanner/significant all-tokens)
        layout (laid-out tokens)
        calls (for [index (range (count tokens))
                    :when (not (contains? #{"$" "@" "::" ":::"} (:text (get tokens (dec index)))))
                    :let [{called :name :as call} (called-at tokens index)]
                    :when (or (contains? attaching-calls called) (contains? listing-calls called)
                              (contains? #{"source" "sys.source" "tar_source"} called))]
                [index call])
        {listings true loads false} (group-by #(contains? listing-calls (:name (second %))) calls)]
    (->> (concat (qualified-imports tokens)
                 (mapcat (fn [[index call]] (called-imports tokens layout index call)) loads)
                 (folder-imports tokens layout (map first listings)))
         (sort-by first)
         (map second)
         (concat (roxygen-imports all-tokens))
         (sort-by :line)
         (mapv #(update % :binds vec)))))

;; A file

(defn- name-chains [tokens]
  (into []
        (keep-indexed (fn [index token]
                        (when-let [written (names/r-name token)]
                          {:name written :index index :called? (= "(" (:text (get tokens (inc index))))})))
        tokens))

(defn- r-structure [tokens text-lines measuring]
  (let [{:keys [holders starts] :as layout} (assoc (laid-out tokens) :depths (structure/bracket-depths tokens))
        framed (frames-over tokens layout)
        assigned (assignments tokens layout)
        locals (local-names tokens layout framed assigned)
        entries (definition-entries tokens layout framed assigned)
        attached? (fn [index]
                    (when-let [holder (nth holders index)]
                      (contains? attaching-calls (:text (get tokens (dec holder))))))
        counted? (fn [{:keys [index assigned? member? through] written :name}]
                   (not (or assigned? member? through (attached? index) (local? tokens framed locals index written))))]
    {:definitions (mapv #(dissoc % :measure) entries)
     :top-level-forms (structure/statement-forms tokens text-lines entries (fn [start _end] start)
                                                 (structure/ranges-between 0 (count tokens)
                                                                           #(and (nil? (nth holders %)) (nth starts %))))
     :measured (measured-entries complection-rules tokens measuring entries)
     :facts (structure/name-facts :r (into [] (map-indexed #(assoc %2 :index %1)) tokens) entries {:counted? counted?})}))

(defn- read-script [path text options]
  (structure/read-structured :r path text (assoc options
                                                 :joined-tokens identity
                                                 :chains-in name-chains
                                                 ;; A roxygen comment goes on to its tags, as
                                                 ;; @param.
                                                 :doc-rules {:doc-lines (partial take-while #(not (string/starts-with? % "@")))})
                             imports-in
                             r-structure))

(def adapter
  {:read read-script
   :link link/with-scopes
   :manifests resolve/manifests
   :index resolve/index
   :resolvers resolve/resolvers})
