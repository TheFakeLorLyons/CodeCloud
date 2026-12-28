(ns codecloud.harness.repl
  "A stand-in REPL. It evaluates a little Clojure in the browser, and
  replies as an nREPL server does. repl=missing makes it a project without
  a server."
  (:require [cljs.reader :as reader]
            [clojure.string :as string]
            [codecloud.harness.common :as common]))

(defonce ^:private repl-namespace (atom "user"))

(defonce ^:private repl-vars (atom {}))

(defonce ^:private printed-output (atom ""))

(deftype ^:private HarnessVar [qualified-name]
  IPrintWithWriter
  (-pr-writer [_ writer _options] (-write writer (str "#'" qualified-name))))

(defn- qualified-name [var-symbol]
  (if (namespace var-symbol) (str var-symbol) (str @repl-namespace "/" var-symbol)))

(defn- printed-line [& values]
  (swap! printed-output str (string/join " " (map #(if (nil? %) "nil" (str %)) values)) "\n")
  nil)

(def ^:private harness-core
  {'+ + '- - '* * 'inc inc 'dec dec 'str str 'range range 'map map 'mapv mapv 'filter filter 'reduce reduce
   'count count 'first first 'rest rest 'last last 'conj conj 'assoc assoc 'update update 'get get 'merge merge
   'vector vector 'list list 'vec vec 'set set 'keys keys 'vals vals 'keyword keyword 'name name 'apply apply
   '= = '< < '> > '<= <= '>= >= 'even? even? 'odd? odd? 'take take 'drop drop 'reverse reverse 'sort sort
   'into into 'max max 'min min 'frequencies frequencies 'zipmap zipmap 'identity identity
   'println printed-line
   '/ (fn [numerator & divisors]
        (if (some zero? divisors) (throw (ex-info "Divide by zero" {})) (apply / numerator divisors)))})

(declare harness-eval)

(defn- harness-fn [locals parameters body]
  (fn [& values]
    (let [scope (merge locals (zipmap parameters values))]
      (last (map #(harness-eval scope %) body)))))

(defn- harness-eval [locals form]
  (cond
    (symbol? form) (cond
                     (contains? locals form) (get locals form)
                     (contains? @repl-vars (qualified-name form)) (get @repl-vars (qualified-name form))
                     (contains? harness-core form) (get harness-core form)
                     :else (throw (ex-info (str "Unable to resolve symbol: " form " in this context") {})))
    (vector? form) (mapv #(harness-eval locals %) form)
    (map? form) (into {} (map (fn [[entry-key entry-value]] [(harness-eval locals entry-key) (harness-eval locals entry-value)])) form)
    (set? form) (into #{} (map #(harness-eval locals %)) form)
    (and (seq? form) (seq form))
    (let [[head & arguments] form]
      (case head
        quote (first arguments)
        ns (do (reset! repl-namespace (str (first arguments))) nil)
        in-ns (do (reset! repl-namespace (str (harness-eval locals (first arguments)))) nil)
        comment nil
        def (let [[var-symbol value] arguments]
              (swap! repl-vars assoc (qualified-name var-symbol) (harness-eval locals value))
              (HarnessVar. (qualified-name var-symbol)))
        defn (let [[fn-symbol & more] arguments
                   [parameters & body] (if (string? (first more)) (rest more) more)]
               (swap! repl-vars assoc (qualified-name fn-symbol) (harness-fn locals parameters body))
               (HarnessVar. (qualified-name fn-symbol)))
        fn (harness-fn locals (first arguments) (rest arguments))
        let (let [[bindings & body] arguments
                  scope (reduce (fn [scope [bound value]] (assoc scope bound (harness-eval scope value)))
                                locals (partition 2 bindings))]
              (last (map #(harness-eval scope %) body)))
        if (let [[condition then otherwise] arguments]
             (if (harness-eval locals condition) (harness-eval locals then) (harness-eval locals otherwise)))
        do (last (map #(harness-eval locals %) arguments))
        (let [function (harness-eval locals head)]
          (when-not (ifn? function)
            (throw (ex-info (str (pr-str function) " cannot be called") {})))
          (apply function (map #(harness-eval locals %) arguments)))))
    :else form))

(defn- harness-replies
  "Output and a value for each form, up to one that fails."
  [id code namespace-name]
  (when namespace-name (reset! repl-namespace namespace-name))
  (let [shown-items 100
        forms (try (reader/read-string (str "[" code "\n]"))
                   (catch :default error error))]
    (conj (if (instance? js/Error forms)
            [{:id id :err (str "Syntax error reading source at (REPL:1).\n" (ex-message forms) "\n")}
             {:id id :ex "class clojure.lang.ExceptionInfo" :status ["eval-error"]}]
            (loop [remaining forms
                   replies []]
              (if-let [form (first remaining)]
                (let [_ (reset! printed-output "")
                      outcome (try {:value (harness-eval {} form)} (catch :default error {:error error}))
                      printed (when (seq @printed-output) [{:id id :out @printed-output}])]
                  (if-let [error (:error outcome)]
                    (into replies (concat printed
                                          [{:id id :err (str "Execution error at " @repl-namespace "/eval (REPL:1).\n"
                                                             (ex-message error) "\n")}
                                           {:id id :ex "class clojure.lang.ExceptionInfo" :status ["eval-error"]}]))
                    (recur (rest remaining)
                           (into replies (concat printed
                                                 [{:id id :ns @repl-namespace
                                                   :value (binding [*print-length* shown-items] (pr-str (:value outcome)))}])))))
                replies)))
          {:id id :status ["done"]})))

(defn- deliver-replies! [deliver! tab replies]
  (doseq [[index reply] (map-indexed vector replies)]
    (common/later! deliver! (+ 80 (* 30 index)) (assoc reply :type :host/repl-output :tab tab))))

(defmethod common/answer! :view/repl-connect [_bundle {:keys [tab port via]} deliver!]
  (let [shown-port (or port 7888)]
    (cond
      (= :calva via)
      (common/later! deliver! 300 {:type :host/repl-status :tab tab :status :connected :via :calva
                                   :message "Calva's REPL, session clj"})

      (and (nil? port) (= "missing" (common/query-parameter "repl")))
      (common/later! deliver! 120 {:type :host/repl-status :tab tab :status :failed
                                   :message "No nREPL port file in this folder or a folder above it. Start an nREPL server there, or type its port and press Enter."})

      :else
      (do (common/later! deliver! 100 {:type :host/repl-status :tab tab :status :connecting :port shown-port
                                       :message (str "Connecting to port " shown-port "…")})
          (common/later! deliver! 450 {:type :host/repl-status :tab tab :status :connected :port shown-port
                                       :message (str "Harness REPL on port " shown-port)})))))

(defmethod common/answer! :view/repl-disconnect [_bundle {:keys [tab]} deliver!]
  (common/later! deliver! 60 {:type :host/repl-status :tab tab :status :disconnected :message "Disconnected."}))

(defmethod common/answer! :view/repl-eval [_bundle {:keys [tab id code] namespace-name :ns} deliver!]
  (deliver-replies! deliver! tab (harness-replies id code namespace-name)))

(defmethod common/answer! :view/repl-load-file [_bundle {:keys [tab id code]} deliver!]
  (let [replies (harness-replies id code nil)
        answered (butlast replies)]
    ;; Loading a file only answers with its last value.
    (deliver-replies! deliver! tab (concat (remove :value answered) (take-last 1 (filter :value answered)) [(last replies)]))))

(defmethod common/answer! :view/repl-load-files [bundle {:keys [tab id paths]} deliver!]
  (let [texts (into {} (for [files (vals (:sources bundle))
                             {:keys [path text]} files]
                         [path text]))
        loaded (for [path paths
                     :let [text (get texts path)]
                     :when text]
                 (do (harness-replies id text nil) path))]
    (deliver-replies! deliver! tab (concat (for [path loaded] {:id id :note (str "Loaded " path)})
                                           [{:id id :value (str "Loaded " (count loaded) " files")}
                                            {:id id :status ["done"]}]))))
