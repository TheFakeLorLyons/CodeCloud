(ns codecloud.languages.shell.read
  "Reads shell scripts for their functions and variables, and the files
  they source and run. Clojure's shell calls are read here too."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.shell.resolve :as resolve]
            [codecloud.languages.structure :as structure
             :refer [measured-entries statement-forms]]))

(def ^:private complection-rules
  {:decisions #{"if" "elif" "for" "while" "until" "select"}
   :decision-operators #{"&&" "||" ";;"}
   :asynchronous-words #{"wait" "nohup" "disown" "coproc" "parallel"}
   :asynchronous-operators #{"&"}
   :state-words #{"export" "unset" "cd" "pushd" "popd"}})

;; Structure, by keywords

(def ^:private shell-openers #{"if" "for" "while" "until" "case" "select"})

(def ^:private shell-closers #{"fi" "done" "esac"})

(defn- shell-opener? [{:keys [kind text]}]
  (or (and (= :special kind) (contains? shell-openers text))
      (and (= :bracket kind) (contains? #{"(" "{"} text))
      (and (= :reader kind) (= "$(" text))))

(defn- shell-closer? [{:keys [kind text]}]
  (or (and (= :special kind) (contains? shell-closers text))
      (and (= :bracket kind) (contains? #{")" "}"} text))
      (and (= :reader kind) (= ")" text))))

(def ^:private closers
  {"if" "fi" "for" "done" "while" "done" "until" "done" "select" "done" "case" "esac" "(" ")" "$(" ")" "{" "}"})

(defn- separator?
  "A command may follow it. Merged operators hold two, as the :; in do :; done."
  [{:keys [kind text]}]
  (or (and (= :text kind) (re-find #";$|^(?:&|\||&&|\|\||\|&|;&|;;&)$" text))
      (= :bracket kind)
      (and (= :reader kind) (contains? #{"$(" ")"} text))))

(defn- argument?
  "while and done are ordinary words here."
  [{:keys [kind line]} previous]
  (boolean (and (= :special kind)
                previous
                (= line (:line previous))
                (not= :special (:kind previous))
                (not (separator? previous)))))

(defn- shell-depths
  "A closer counts only for its own opener, since the ) after a case
  pattern closes nothing."
  [tokens]
  (loop [remaining (seq tokens)
         previous nil
         awaited []
         depths []]
    (if-let [{:keys [text line] :as token} (first remaining)]
      (let [depth (count awaited)
            word? (argument? token previous)
            ;; A backslash carries on to the next line.
            passed (if (and previous (= "\\" text)) (assoc previous :line (inc line)) token)]
        (cond
          (and (not word?) (shell-closer? token) (= text (peek awaited)))
          (recur (next remaining) passed (pop awaited) (conj depths (dec depth)))
          (and (not word?) (shell-opener? token))
          (recur (next remaining) passed (conj awaited (get closers text)) (conj depths depth))
          :else (recur (next remaining) passed awaited (conj depths depth))))
      depths)))

(defn- shell-items
  "[[start end]] of top-level commands, continued by backslashes, pipes, && and ||."
  [tokens depths]
  (if (empty? tokens)
    []
    (loop [index 1
           start 0
           found []]
      (if (>= index (count tokens))
        (conj found [start (count tokens)])
        (let [token (nth tokens index)
              previous (nth tokens (dec index))
              breaks? (and (zero? (nth depths index))
                           (not (:continues? token))
                           (not (shell-closer? token))
                           (> (:line token) (:line previous))
                           (not (contains? #{"\\" "|" "&&" "||"} (:text previous)))
                           (not (and (= :reader (:kind previous)) (string/starts-with? (:text previous) "<<"))))]
          (if breaks?
            (recur (inc index) index (conj found [start index]))
            (recur (inc index) start found)))))))

(defn- shell-function
  "The body is { }, ( ), or a bare case, if, or loop."
  [tokens depths index]
  (let [{function-name :text :keys [line]} (nth tokens index)
        most-tokens-between 3 ; the name's own ( and ), and what opens the body
        open (some #(when (and (shell-opener? (nth tokens %))
                               (not (and (= "(" (:text (nth tokens %))) (= ")" (:text (get tokens (inc %)))))))
                      %)
                   (range (inc index) (min (count tokens) (+ 1 most-tokens-between index))))]
    (when open
      (let [close (or (some #(when (and (shell-closer? (nth tokens %)) (= (nth depths open) (nth depths %))) %)
                            (range (inc open) (count tokens)))
                      (dec (count tokens)))
            base (nth depths open)]
        {:name function-name
         :kind :function
         :private? (string/starts-with? function-name "_")
         :line line
         :end-line (:line (nth tokens close))
         :measure {:start (if (= :bracket (:kind (nth tokens open))) (inc open) open)
                   :end close
                   :nesting (reduce max 0 (keep #(when (shell-opener? (nth tokens %)) (- (nth depths %) base))
                                                (range (inc open) close)))}}))))

(defn- shell-functions [tokens depths]
  (loop [index 0
         found []]
    (if (>= index (count tokens))
      found
      (if-let [entry (when (= :definition (:kind (nth tokens index))) (shell-function tokens depths index))]
        (recur (inc (get-in entry [:measure :end])) (conj found entry))
        (recur (inc index) found)))))


;; Imports

(defn- redirection? [{:keys [kind text]}]
  (and (= :text kind) (contains? #{">" "<"} text)))

(defn- commands
  "Each a vector of {:text :line} words. Leaves out redirections and here
  documents."
  [tokens]
  (let [finish-word (fn [{:keys [word] :as state}]
                      (cond-> (assoc state :word nil)
                        (and word (not (:redirected? state)))
                        (update :command conj {:text (string/replace (:text word) #"[\"']" "") :line (:line word)})
                        word (assoc :redirected? false)))
        finish-command (fn [state]
                         (let [state (finish-word state)]
                           (cond-> (assoc state :command [])
                             (seq (:command state)) (update :found conj (:command state)))))]
    (:found
     (finish-command
      (reduce (fn [{:keys [word heredoc-line last-token] :as state} {:keys [kind text line] :as token}]
                (let [new-line? (and last-token (> line (:line last-token)) (not= "\\" (:text last-token)))
                      state (cond-> (assoc state :last-token token)
                              new-line? finish-command)]
                  (cond
                    (and heredoc-line (> line heredoc-line))
                    (if (= :reader kind) (assoc state :heredoc-line nil) state)

                    (and (= :reader kind) (string/starts-with? text "<<"))
                    (assoc (finish-command state) :heredoc-line line)

                    (or (= :space kind) (= :comment kind) (= "\\" text)) (finish-word state)
                    (separator? token) (finish-command state)
                    (redirection? token) (assoc (finish-word state) :redirected? true)
                    (and word (= line (:line word)) (= (:column token) (:end word)))
                    (assoc state :word (assoc word :text (str (:text word) text) :end (+ (:column token) (count text))))
                    :else (assoc (finish-word state) :word {:text text :line line :end (+ (:column token) (count text))}))))
              {:found [] :command [] :word nil :heredoc-line nil :last-token nil :redirected? false}
              tokens)))))

(def ^:private prefix-words
  "May stand before the command they run."
  #{"sudo" "exec" "time" "nohup" "env" "command" "builtin" "then" "do" "else" "if" "elif" "while" "until" "!"})

(def ^:private interpreters
  "How each names the file it runs. Other languages' :shebangs take a path."
  (merge (zipmap (mapcat :shebangs catalog/languages) (repeat :path))
         {"source" :source "." :source
          "python" :python "python3" :python "python2" :python "pypy" :python "pypy3" :python
          "bb" :clojure "clojure" :clojure "clj" :clojure
          "bun" :path "nbb" :path "perl" :path}))

(defn- assignment? [word]
  (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" word))

(defn- option? [word]
  (string/starts-with? word "-"))

(defn- following [words flag]
  (second (drop-while #(not= flag %) words)))

(defn- runs-code?
  "As in python -c and node -e, where code stands in place of a file."
  [command-name rule arguments]
  (let [code-option (cond
                      (or (= :python rule) (contains? (:shebangs (catalog/language :shell)) command-name)) #"-[A-Za-z]*c"
                      (= "php" command-name) #"-r"
                      :else #"-[A-Za-z]*[eE]|-p|--eval|--print")]
    (some #(re-matches code-option %) (take-while option? arguments))))

(defn- run-of
  "{:specifier :resolver :kind}, or nil."
  [words]
  (let [[command-name & arguments] (drop-while #(or (contains? prefix-words %) (assignment? %)) words)
        operands (remove option? arguments)
        rule (get interpreters command-name)]
    (cond
      (nil? command-name) nil
      (and (contains? #{:python :path} rule) (runs-code? command-name rule arguments)) nil
      (= :source rule) (when-let [operand (first arguments)] {:specifier operand :resolver :path :kind :source :brings-all? true})
      (= :python rule) (if-let [module (following arguments "-m")]
                         {:specifier module :resolver :python-module :kind :invoke}
                         (when-let [operand (first operands)] {:specifier operand :resolver :path :kind :invoke}))
      (= :clojure rule) (if-let [namespace-name (following arguments "-m")]
                          {:specifier namespace-name :resolver :clojure-namespace :kind :invoke}
                          (when-let [operand (or (following arguments "-f") (following arguments "--file")
                                                 (first (filter #(re-find #"\.(?:clj|cljc|bb)$" %) operands)))]
                            {:specifier operand :resolver :path :kind :invoke}))
      (= :path rule) (when-let [operand (first operands)] {:specifier operand :resolver :path :kind :invoke})
      (string/includes? command-name "/") {:specifier command-name :resolver :path :kind :invoke})))

(defn- imports-of-commands [command-list]
  (into []
        (keep (fn [words]
                (when-let [run (run-of (mapv :text words))]
                  (assoc run :line (:line (first words)) :binds []))))
        command-list))

(defn command-imports
  "For a command line another language passes to a shell."
  [command-text line]
  (mapv #(assoc % :line line)
        (imports-of-commands (commands (scanner/token-stream :shell [command-text])))))

;; Variables

(def ^:private declaring-words #{"export" "readonly" "declare" "typeset"})

(defn- assigned-name [word]
  (second (re-find #"^([A-Za-z_][A-Za-z0-9_]*)=" word)))

(defn- declared-names
  "A=1 before a command sets A for that command alone, and doesn't count."
  [words]
  (let [[command-name & arguments :as command] (drop-while #(contains? prefix-words %) words)
        options (filter option? arguments)
        operands (remove option? arguments)]
    (cond
      (contains? declaring-words command-name)
      (cond
        (some #(re-find #"^-[A-Za-z]*[fFp]" %) options) []
        (contains? #{"declare" "typeset"} command-name) (keep #(or (assigned-name %) (re-matches #"[A-Za-z_]\w*" %)) operands)
        :else (keep assigned-name operands))
      (and (seq command) (every? assigned-name command)) (map assigned-name command)
      :else [])))

(defn- shell-values
  "Set outside `functions`."
  [tokens functions]
  (let [in-function? (fn [line] (some #(<= (:line %) line (:end-line %)) functions))]
    (->> (for [command (commands tokens)
               :let [line (:line (first command))]
               :when (not (in-function? line))
               variable (declared-names (map :text command))]
           {:name variable :kind :value :private? (string/starts-with? variable "_") :line line :end-line line})
         structure/first-of-each-name)))

(defn- shell-structure [tokens text-lines measuring]
  (let [depths (shell-depths tokens)
        functions (shell-functions tokens depths)
        definitions (into (mapv #(dissoc % :measure) functions) (shell-values tokens functions))]
    {:definitions definitions
     :top-level-forms (statement-forms tokens text-lines functions (fn [start _end] start) (shell-items tokens depths))
     :measured (measured-entries complection-rules tokens measuring functions)
     :facts (structure/name-facts :shell tokens definitions)}))

(defn- read-script [path text options]
  (structure/read-structured :shell path text options
                             (comp imports-of-commands commands)
                             shell-structure))

(def adapter {:read read-script :resolvers resolve/resolvers})
