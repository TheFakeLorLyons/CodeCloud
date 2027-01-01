(ns codecloud.presentation.repl-state
  "The REPL pane: tabs of nREPL, Calva, and shell sessions. Functions take
  the whole view state and return {:state :effects}."
  (:require [clojure.string :as string]
            [codecloud.languages.clojure.resolve :as resolve]
            [codecloud.model.source :as source]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.windows-state :as windows-state]))

(def initial
  {:open? false
   :tabs []
   :active nil
   :evaluating nil
   :tabs-made 0
   :requests-made 0
   :sessions {}
   :following nil
   :geometry nil
   :left-geometry nil
   :menu-open? false
   :terminals []
   :calva? false})

(defn- session-path [tab] [:repl :sessions tab])

(defn session [state tab]
  (get-in state (session-path tab)))

(defn active-session [state]
  (session state (get-in state [:repl :active])))

(defn- chosen-tab [state tab]
  (or tab (get-in state [:repl :active])))

(defn tab-label [{:keys [kind status message label port via]}]
  (cond
    (= :shell kind) (or label "Shell")
    (= :calva via) (if (= :connecting status) "Calva…" "Calva")
    :else
    (case status
      :connected (if-let [[_ runtime port-text] (some->> message (re-matches #"(\S+).* on port (\d+)"))]
                   (str runtime " " port-text)
                   (str "REPL " port))
      :connecting "REPL…"
      "REPL")))

(defn tab-title [{:keys [kind message cwd label]}]
  (if (= :shell kind)
    (str (or label "Shell") (when cwd (str " in " cwd)))
    (or message "REPL")))

;; The log

(defn- with-log
  "Joins the last entry when it continues the same output."
  [state tab kind text id]
  (let [kept-entries 400
        longest-entry 20000
        clipped (fn [entry-text]
                  (if (> (count entry-text) longest-entry)
                    (subs entry-text (- (count entry-text) longest-entry))
                    entry-text))
        {:keys [log entries-made]} (session state tab)
        last-entry (peek log)]
    (cond
      (nil? (session state tab)) state

      (and last-entry (contains? #{:out :err} kind) (= kind (:kind last-entry)) (= id (:id last-entry)))
      (assoc-in state (conj (session-path tab) :log (dec (count log))) (update last-entry :text #(clipped (str % text))))

      :else
      (let [kept (if (>= (count log) kept-entries) (subvec log (- (count log) (dec kept-entries))) log)]
        (update-in state (session-path tab) assoc
                   :log (conj kept {:number entries-made :kind kind :text (clipped text) :id id})
                   :entries-made (inc entries-made))))))

(defn- echoed
  "The first lines of code sent from a file."
  [code]
  (let [most-lines 12
        code-lines (string/split-lines (string/trim code))]
    (str (string/join "\n" (take most-lines code-lines))
         (when (> (count code-lines) most-lines) "\n…"))))

(defn prompt [namespace-name]
  (str (or namespace-name "user") "=> "))

(defn shell-prompt [{:keys [cwd]}]
  (let [folder (when cwd (last (remove string/blank? (string/split cwd #"[/\\]"))))]
    (str (or folder "") (when folder " ") "$ ")))

(defn- remembered-input [history text]
  (let [kept-inputs 100]
    (vec (take-last kept-inputs (conj (filterv #(not= text %) history) text)))))

(defn- next-request [state]
  (let [number (get-in state [:repl :requests-made])]
    [(assoc-in state [:repl :requests-made] (inc number)) (str "eval-" number) number]))

;; Tabs

(defn- new-session [kind following]
  (cond-> {:kind kind :log [] :entries-made 0 :history [] :pending {} :message nil}
    (= :repl kind) (assoc :status :disconnected :port nil :ns (:ns following) :ns-path (:path following))
    (= :shell kind) (assoc :status :starting :label "Shell" :cwd nil)))

(defn- tab-number [tab]
  (or (some-> (re-matches #"tab-(\d+)" (str tab)) second parse-long) 0))

(defn- with-tab [state tab kind]
  (cond-> (-> state
              (update-in [:repl :tabs-made] max (tab-number tab))
              (update-in [:repl :tabs] conj tab)
              (assoc-in [:repl :active] tab)
              (assoc-in (session-path tab) (new-session kind (get-in state [:repl :following]))))
    (= :repl kind) (assoc-in [:repl :evaluating] tab)))

(defn- opened-tab [state kind]
  (let [tab (str "tab-" (inc (get-in state [:repl :tabs-made])))]
    [(with-tab state tab kind) tab]))

(defn- ensure-tab
  "Adds a tab the host knows and the view doesn't, as after a reload."
  [state tab kind]
  (if (or (nil? tab) (session state tab))
    state
    (let [{:keys [active evaluating]} (:repl state)]
      (cond-> (with-tab state tab kind)
        active (assoc-in [:repl :active] active)
        (and evaluating (= :repl kind)) (assoc-in [:repl :evaluating] evaluating)))))

(defn- connecting [state tab message]
  (update-in state (session-path tab) assoc :status :connecting :message message))

(defn- open-pane [state]
  (update state :repl assoc :open? true :menu-open? false))

(defn- connect-tab [state tab]
  (let [via (:via (session state tab))]
    (changed (connecting state tab (if (= :calva via) "Joining Calva's REPL…" "Looking for an nREPL server…"))
             (send-effect :view/repl-connect (cond-> {:tab tab} via (assoc :via via))))))

(defn- new-repl-tab
  "`via` is :calva to join Calva's REPL. Otherwise the project's port file
  says where to connect."
  ([state] (new-repl-tab state nil))
  ([state via]
   (let [[state tab] (opened-tab state :repl)]
     (connect-tab (cond-> (open-pane state) via (assoc-in (conj (session-path tab) :via) via)) tab))))

(defn new-shell-tab
  "`terminal-id` joins an open terminal. `agent` starts Claude Code in it,
  with its :prompt when it has one."
  ([state terminal-id] (new-shell-tab state terminal-id nil))
  ([state terminal-id {:keys [prompt] :as agent}]
   (let [[state tab] (opened-tab state :shell)]
     (changed (open-pane state)
              (send-effect :view/shell-open (cond-> {:tab tab}
                                              terminal-id (assoc :terminal terminal-id)
                                              agent (assoc :start-agent? true)
                                              prompt (assoc :prompt prompt)))))))

(defn- toggle-repl [state]
  (let [{:keys [open? active]} (:repl state)
        shown (active-session state)]
    (cond
      open? (changed (update state :repl assoc :open? false :menu-open? false))
      (nil? shown) (new-repl-tab state)
      (and (= :repl (:kind shown)) (= :disconnected (:status shown))) (connect-tab (open-pane state) active)
      :else (changed (open-pane state)))))

(defn- select-tab [state tab]
  (if (session state tab)
    (changed (cond-> (update state :repl assoc :active tab :menu-open? false)
               (= :repl (:kind (session state tab))) (assoc-in [:repl :evaluating] tab)))
    (unchanged state)))

(defn show-tab
  "Unless the grid shows it already."
  [state tab]
  (if (windows-state/pinned? state {:kind :repl :id tab})
    (unchanged state)
    (select-tab (open-pane state) tab)))

(defn- without-waiting-results
  "Of a tab that closes, since none of them will come."
  [state tab]
  (let [pending (:pending (session state tab))]
    (update state :inline-results
            #(into {} (remove (fn [[_place {:keys [id status]}]] (and (= :pending status) (contains? pending id)))) %))))

(defn- close-tab [state tab]
  (if-not (session state tab)
    (unchanged state)
    (let [{:keys [tabs active evaluating sessions]} (:repl state)
          remaining (filterv #(not= tab %) tabs)
          position (.indexOf tabs tab)
          neighbor (get remaining (max 0 (dec position)))
          first-repl (some #(when (= :repl (get-in sessions [% :kind])) %) remaining)
          item {:kind :repl :id tab}
          pinned? (windows-state/pinned? state item)
          closed (cond-> (-> state
                             (without-waiting-results tab)
                             (update-in [:repl :sessions] dissoc tab)
                             (update :repl assoc
                                     :tabs remaining
                                     :active (if (= tab active) neighbor active)
                                     :evaluating (if (= tab evaluating) first-repl evaluating)))
                   pinned? (windows-state/forget-item item))]
      (changed closed
               (send-effect :view/repl-close {:tab tab})
               (when pinned? (windows-state/remember-grid closed))))))

(defn- pin-session [state tab]
  (if-let [{:keys [kind]} (session state tab)]
    (let [{pinned :state :keys [effects]} (windows-state/pin state {:kind :repl :id tab :session kind})
          in-grid (windows-state/shown-session-ids pinned)
          others (remove #(or (= tab %) (contains? in-grid %)) (get-in pinned [:repl :tabs]))]
      {:state (cond
                (not= tab (get-in pinned [:repl :active])) pinned
                (seq others) (assoc-in pinned [:repl :active] (last others))
                :else (assoc-in pinned [:repl :open?] false))
       :effects effects})
    (unchanged state)))

(defn revived
  "Replaces grid sessions that ended with VS Code."
  [state live-tabs]
  (let [live (set live-tabs)
        ended (for [{:keys [tabs]} (get-in state [:grid :cells])
                    {:keys [kind id] :as item} tabs
                    :when (and (= :repl kind) (not (contains? live id)) (nil? (session state id)))]
                item)
        ;; Numbered past every tab in the grid, so none takes the id of an
        ;; ended session.
        numbered (update-in state [:repl :tabs-made] #(reduce max % (map (comp tab-number :id) ended)))]
    (reduce (fn [{revived-state :state :keys [effects]} {session-kind :session :as item}]
              (let [shell? (= :shell session-kind)
                    [opened tab] (opened-tab revived-state (if shell? :shell :repl))
                    replaced (windows-state/replace-item opened item {:kind :repl :id tab :session session-kind})]
                {:state (cond-> replaced (not shell?) (connecting tab "Looking for an nREPL server…"))
                 :effects (conj effects (if shell?
                                          (send-effect :view/shell-open {:tab tab})
                                          (send-effect :view/repl-connect {:tab tab})))}))
            {:state numbered :effects []}
            ended)))

(defn- toggle-menu [state]
  (let [opening? (not (get-in state [:repl :menu-open?]))]
    (changed (assoc-in state [:repl :menu-open?] opening?)
             (when opening? (send-effect :view/list-terminals {})))))

;; Typing into a tab

(defn- port-target [text]
  (when-let [[_ host port] (re-matches #"(?:([^\s:]+):)?(\d{1,5})" text)]
    (cond-> {:port (parse-long port)}
      host (assoc :host host))))

(defn- repl-submit
  "A port while unconnected, else code."
  [state tab text]
  (let [code (string/trim text)
        {:keys [status ns-path via] namespace-name :ns} (session state tab)
        target (when (and (not= :connected status) (not= :calva via)) (port-target code))]
    (cond
      (string/blank? code) (unchanged state)

      target
      (changed (connecting state tab (str "Connecting to port " (:port target) "…"))
               (send-effect :view/repl-connect (assoc target :tab tab)))

      :else
      (let [[state id] (next-request state)]
        (changed (-> state
                     (update-in (conj (session-path tab) :history) remembered-input code)
                     (assoc-in (conj (session-path tab) :pending id) {:origin :pane :ns namespace-name :path ns-path})
                     (with-log tab :input (str (prompt namespace-name) code) id))
                 (send-effect :view/repl-eval (cond-> {:tab tab :id id :code code}
                                                namespace-name (assoc :ns namespace-name)
                                                ns-path (assoc :path ns-path))))))))

(defn- shell-submit
  "While a command runs, the line is its input."
  [state tab text]
  (let [command (string/trim text)
        current (session state tab)
        remembered (fn [state line]
                     (cond-> state
                       (not (string/blank? line)) (update-in (conj (session-path tab) :history) remembered-input line)))]
    (cond
      (contains? #{:closed :failed} (:status current))
      (unchanged (with-log state tab :err "This terminal is gone. Open another shell with +.\n" nil))

      (= :running (:status current))
      (changed (remembered state text)
               (send-effect :view/shell-input {:tab tab :text text}))

      (string/blank? command) (unchanged state)

      :else
      (let [[state id] (next-request state)]
        (changed (-> state
                     (remembered command)
                     (assoc-in (conj (session-path tab) :pending id) {:origin :shell})
                     (assoc-in (conj (session-path tab) :status) :running)
                     (with-log tab :input (str (shell-prompt current) command) id))
                 (send-effect :view/shell-run {:tab tab :id id :command command}))))))

(defn- submit ([state text] (submit state text nil))
  ([state text tab]
   (let [tab (chosen-tab state tab)]
     (case (:kind (session state tab))
       :repl (repl-submit state tab text)
       :shell (shell-submit state tab text)
       (unchanged state)))))

(defn- interrupt [state & [tab]]
  (let [tab (chosen-tab state tab)
        {:keys [kind pending]} (session state tab)]
    (cond
      (and (= :repl kind) (seq pending)) (changed state (send-effect :view/repl-interrupt {:tab tab}))
      (= :shell kind) (changed state (send-effect :view/shell-interrupt {:tab tab}))
      :else (unchanged state))))

(defn- interrupt-evaluations [state]
  (let [{:keys [tabs sessions]} (:repl state)
        running (filter (fn [tab]
                          (let [{:keys [kind pending]} (get sessions tab)]
                            (and (= :repl kind) (seq pending))))
                        tabs)]
    (apply changed state (map #(send-effect :view/repl-interrupt {:tab %}) running))))

(defn- connect-shown [state & [tab]]
  (let [tab (chosen-tab state tab)]
    (if (= :repl (:kind (session state tab)))
      (connect-tab state tab)
      (unchanged state))))

(defn- disconnect-shown [state & [tab]]
  (let [tab (chosen-tab state tab)]
    (if (= :repl (:kind (session state tab)))
      (changed state (send-effect :view/repl-disconnect {:tab tab}))
      (unchanged state))))

(defn- clear-log [state & [tab]]
  (let [tab (chosen-tab state tab)
        {:keys [terminal?] :as tab-session} (session state tab)]
    (cond
      (nil? tab-session) (unchanged state)
      terminal? (changed state [:clear-terminal tab])
      :else (unchanged (assoc-in state (conj (session-path tab) :log) [])))))

;; Following pages

(def ^:private clojure-dialects #{"clj" "cljs" "cljc" "bb"})

(defn- clojure-file [node]
  (some #(when (contains? clojure-dialects (:dialect %)) %) (:files node)))

(defn- page-meant
  "The page that code from the file at `path` means by a namespace, since a
  project and its copy can both declare it."
  [state path namespace-name]
  (let [nodes (get-in state [:working-snapshot :namespaces])
        declaring (for [[page-id {declared :namespace :keys [files]}] nodes
                        :when (= namespace-name declared)
                        file files]
                    {:path (:path file) :namespace declared :unit page-id})]
    (get nodes (or (some #(when (= path (:path %)) (:unit %)) declaring)
                   (resolve/page-meant (resolve/shared-namespaces declaring) (str path) namespace-name)
                   (:unit (first declaring))))))

(defn default-namespace
  "What Clojure uses for a script that names none."
  [path]
  (if (string/ends-with? (str path) ".cljs") "cljs.user" "user"))

(defn file-code
  "The file's text, with an ns form on its first line when it has none, so
  line numbers hold."
  [path text]
  (if (forms-state/namespace-at (forms-state/read-forms (editing-state/text-lines text)) [0 0])
    text
    (str "(ns " (default-namespace path) ") " text)))

(defn ns-form
  "{:code :line :column}, one-based, or nil when the file names another namespace."
  [text namespace-name]
  (let [lines (editing-state/text-lines text)
        forms (forms-state/read-forms lines)
        form (forms-state/namespace-form forms)
        [line column] (:start form)]
    (when (and form (= namespace-name (forms-state/namespace-at forms (:start form))))
      {:code (forms-state/form-text lines form) :line (inc line) :column (inc column)})))

(defn ns-form-note [namespace-name path]
  (str "The REPL had not loaded " namespace-name ", so its ns form in "
       (source/file-name (str path)) " goes first."))

(defn follow-page
  "The REPL that evaluates moves to the page's namespace."
  [state namespace-id]
  (let [node (get-in state [:snapshot :namespaces namespace-id])
        file (clojure-file node)
        tab (get-in state [:repl :evaluating])
        namespace-name (when file
                         (or (:namespace node) (default-namespace (:path file))))]
    (if namespace-name
      (let [following {:namespace-id namespace-id :ns namespace-name :path (:path file)}]
        (cond-> (assoc-in state [:repl :following] following)
          (= :repl (:kind (session state tab)))
          (update-in (session-path tab) assoc :ns namespace-name :ns-path (:path file))))
      state)))

;; Evaluating from pages

(defn load-order
  "Each file after those it requires. Only files for the same platform."
  [snapshot namespace-id]
  (let [nodes (:namespaces snapshot)
        root-dialect (:dialect (clojure-file (get nodes namespace-id)))
        runs-beside {"clj" ["clj" "cljc" "bb"]
                     "bb" ["bb" "clj" "cljc"]
                     "cljc" ["cljc" "clj"]
                     "cljs" ["cljs" "cljc"]}
        dialects (get runs-beside root-dialect [])
        loadable (fn [node]
                   (some (fn [dialect] (some #(when (= dialect (:dialect %)) (:path %)) (:files node))) dialects))
        visit (fn visit [[order seen] id]
                (if (contains? seen id)
                  [order seen]
                  (let [node (get nodes id)
                        path (when node (loadable node))]
                    (if (nil? path)
                      [order (conj seen id)]
                      (let [[order seen] (reduce visit [order (conj seen id)] (:requires node))]
                        [(conj order path) seen])))))]
    (first (visit [[] #{}] namespace-id))))

(defn evaluation
  "{:code :start :end :namespace-name} or {:notice}. Scopes are Calva's."
  [{:keys [lines caret language path] :as buffer} scope]
  (let [read-forms (delay (forms-state/read-forms lines))
        namespace-at (fn [position]
                       (or (forms-state/namespace-at @read-forms position) (default-namespace path)))
        whole (fn [form]
                (cond
                  (nil? form) {:notice "Put the caret in or beside a form to evaluate it."}
                  (not (:closed? form)) {:notice "The form at the caret is not closed."}
                  :else {:code (forms-state/form-text lines form) :start (:start form) :end (:end form)
                         :namespace-name (namespace-at (:start form))}))
        up-to (fn [start end]
                (let [code (str (string/trimr (forms-state/form-text lines {:start start :end end}))
                                (forms-state/closing-brackets @read-forms start end))]
                  (if (string/blank? code)
                    {:notice "Nothing comes before the caret to evaluate."}
                    {:code code :start start :end end :namespace-name (namespace-at start)})))
        [selection-start selection-end] (when (editing-state/selected? buffer) (editing-state/ordered buffer))]
    (cond
      (not= :clojure language)
      {:notice "Only Clojure files evaluate in the REPL."}

      (contains? #{:file :file-with-requires} scope)
      {:code (file-code path (string/join "\n" lines))
       :start [0 0] :end [0 0]
       :namespace-name (or (forms-state/namespace-at @read-forms [0 0]) (default-namespace path))}

      (and selection-start (= :form scope))
      {:code (editing-state/selected-text buffer) :start selection-start :end selection-end
       :namespace-name (namespace-at selection-start)}

      (and selection-start (= :to-caret scope))
      (up-to selection-start selection-end)

      :else
      (case scope
        :form (whole (forms-state/form-at @read-forms caret))
        :enclosing (whole (or (forms-state/enclosing-at @read-forms caret) (forms-state/top-level-at @read-forms caret)))
        :top-level (whole (forms-state/top-level-at @read-forms caret))
        :to-caret (if-let [enclosing (forms-state/enclosing-at @read-forms caret)]
                    (up-to (:start enclosing) caret)
                    {:notice "Put the caret inside a form to evaluate it up to the caret."})
        :top-level-to-caret (if-let [top (forms-state/top-level-at @read-forms caret)]
                              (up-to (:start top) caret)
                              {:notice "Put the caret in or beside a form to evaluate it."})
        :file-to-caret (up-to [0 0] caret)))))

(defn- pruned-results [results]
  (let [kept-results 24]
    (if (> (count results) kept-results)
      (into {} (take-last kept-results (sort-by (comp :order val) results)))
      results)))

(defn- evaluation-tab
  "The REPL last shown, else the first."
  [state]
  (let [{:keys [evaluating tabs sessions]} (:repl state)]
    (if (= :repl (get-in sessions [evaluating :kind]))
      evaluating
      (some #(when (= :repl (get-in sessions [% :kind])) %) tabs))))

(defn- load-message [state scope {:keys [tab id code path namespace-id namespace-name]}]
  (if (= :file scope)
    {:message (send-effect :view/repl-load-file {:tab tab :id id :code code :path path})
     :echo (str "Loading " path)}
    (let [order (load-order (:working-snapshot state) namespace-id)
          paths (if (seq order) order [path])
          required (dec (count paths))]
      {:message (send-effect :view/repl-load-files {:tab tab :id id :paths paths})
       :echo (str "Loading " (or namespace-name path)
                  (case required
                    0 ""
                    1 " and its requires/dependencies, 1 namespace"
                    (str " and its requires/dependencies, " required " namespaces")))})))

(defn- sent-evaluation [state {:keys [id origin scope code path namespace-id namespace-name line column result-key]}]
  (let [[state tab] (if-let [existing (evaluation-tab state)]
                      [state existing]
                      (let [[opened tab] (opened-tab state :repl)] [(open-pane opened) tab]))
        {:keys [message echo]} (if (contains? #{:file :file-with-requires} scope)
                                 (load-message state scope {:tab tab :id id :code code :path path
                                                            :namespace-id namespace-id :namespace-name namespace-name})
                                 {:message (send-effect :view/repl-eval {:tab tab :id id :code code :ns namespace-name
                                                                         :path path :line line :column column})
                                  :echo (echoed code)})]
    [(-> state
         (assoc-in (conj (session-path tab) :pending id)
                   (cond-> {:origin origin :ns namespace-name :path path} result-key (assoc :result-key result-key)))
         (with-log tab :input (str (prompt namespace-name) echo) id))
     message]))

(defn- evaluate
  "`scope` also takes :file and :file-with-requires."
  [state scope]
  (let [{:keys [path namespace-id proposed?]} (:editing state)
        buffer (when-not proposed? (get-in state [:buffers path]))
        {:keys [notice code start end namespace-name]} (when buffer (evaluation buffer scope))]
    (cond
      proposed? (unchanged (with-notice state "This code isn't in the file yet. Accept the change to evaluate it."))
      (nil? buffer) (unchanged state)
      notice (unchanged (with-notice state notice))
      :else
      (let [[state id number] (next-request state)
            [start-line start-column] start
            [end-line end-column] end
            ;; A selection of whole lines ends at the start of the next.
            result-line (if (and (zero? end-column) (> end-line start-line)) (dec end-line) end-line)
            line-text (nth (:lines buffer) result-line)
            result-key [path result-line]
            [state message] (sent-evaluation state {:id id :origin :page :scope scope :code code :path path
                                                    :namespace-id namespace-id :namespace-name namespace-name
                                                    :line (inc start-line) :column (inc start-column)
                                                    :result-key result-key})]
        (changed (-> state
                     (assoc-in [:inline-results result-key]
                               {:id id
                                :order number
                                :namespace-id namespace-id
                                :path path
                                :line result-line
                                :column (editing-state/visual-column line-text (count line-text) page/tab-size)
                                :line-text line-text
                                :loading? (contains? #{:file :file-with-requires} scope)
                                :status :pending})
                     (update :inline-results pruned-results))
                 message)))))

(defn- take-evaluation
  "From one of VS Code's own editors."
  [state {:keys [id scope code path namespace-id namespace-name line column]}]
  (let [page-id (or namespace-id
                    (some (fn [[candidate node]] (when (some #(= path (:path %)) (:files node)) candidate))
                          (get-in state [:working-snapshot :namespaces])))
        [state message] (sent-evaluation (cond-> state page-id (follow-page page-id))
                                         {:id id :origin :editor :scope scope :code code :path path
                                          :namespace-id page-id :namespace-name namespace-name
                                          :line line :column column})]
    (changed state message)))

(defn- load-following [state & [tab]]
  (let [{:keys [namespace-id path] namespace-name :ns} (get-in state [:repl :following])
        tab (chosen-tab state tab)]
    (if (and namespace-id (= :repl (:kind (session state tab))))
      (let [[state id] (next-request state)
            order (load-order (:working-snapshot state) namespace-id)
            paths (if (seq order) order [path])]
        (changed (-> state
                     (assoc-in (conj (session-path tab) :pending id) {:origin :pane :ns namespace-name :path path})
                     (with-log tab :input (str (prompt namespace-name) "Loading " namespace-name " and its requires/dependencies") id))
                 (send-effect :view/repl-load-files {:tab tab :id id :paths paths})))
      (unchanged (with-notice state "Click a Clojure page first, so the REPL knows which namespace to load.")))))

;; Replies

(defn error-summary
  "The last line of the output, or the class when Clojure prints the error as null."
  [err ex]
  (let [lines (remove string/blank? (string/split-lines (or err "")))
        error-line (last lines)
        class-name (fn [text]
                     (when text
                       (or (second (re-find #"\(([\w.$]+)\) at " text))
                           (second (re-find #"(?:class )?(?:[\w$]+\.)*([\w$]+)$" (string/trim text))))))]
    (cond
      (nil? error-line) (some-> ex class-name)
      (contains? #{"null" "nil"} (string/trim error-line)) (or (class-name (last (butlast lines)))
                                                               (some-> ex class-name)
                                                               error-line)
      :else error-line)))

(defn- finished-result [{:keys [status err ex] :as result} words]
  (if (= :value status)
    result
    (assoc result
           :status :error
           :text (cond
                   (contains? words "interrupted") "Interrupted"
                   (contains? words "namespace-not-found") "Namespace not loaded"
                   (contains? words "not-connected") "Not connected"
                   (contains? words "connection-closed") "Connection closed"
                   :else (or (error-summary err ex) "No value")))))

(defn answered-result
  "`words` are the reply's status. An error outweighs a value."
  [result {:keys [err value ex]} words]
  (let [longest-error 2000]
    (cond-> result
      value (assoc :status :value :text value)
      err (update :err #(let [joined (str % err)]
                          (subs joined (max 0 (- (count joined) longest-error)))))
      ex (assoc :ex ex)
      (or ex (contains? words "eval-error")) (assoc :status :error)
      (contains? words "done") (finished-result words))))

(defn- take-repl-status [state {:keys [tab status port message via]}]
  (let [state (ensure-tab state tab :repl)
        {previous-status :status previous-message :message} (session state tab)]
    (cond-> (update-in state (session-path tab) assoc :status status :port port :message message)
      via (assoc-in (conj (session-path tab) :via) via)
      (and message (not= [status message] [previous-status previous-message])) (with-log tab :info message nil)
      (= :failed status) (assoc-in [:repl :open?] true))))

(defn- unresolved-hint
  "Says which file to load, or which namespaces define the name. `path` is
  the file the code came from."
  [state path request-ns err]
  (when-let [[_ symbol-text] (re-find #"(?:Unable to resolve symbol|Could not resolve symbol|Use of undeclared Var):? ([^\s,]+)" err)]
    (let [symbol-name (name (symbol symbol-text))
          most-named 3
          nodes (get-in state [:working-snapshot :namespaces])
          defines? (fn [node] (some #(= symbol-name (:name %)) (:definitions node)))
          own (page-meant state path request-ns)]
      (if (and own (defines? own))
        (str symbol-name " is defined in " (:path (clojure-file own)) ", which this REPL has not loaded. "
             "Ctrl+Alt+C Enter on its page loads it, as does the load button above.")
        (let [definers (sort (keep (fn [[id node]] (when (and (= :namespace (:kind node)) (defines? node)) id)) nodes))]
          (when (seq definers)
            (str symbol-name " is defined in " (string/join ", " (take most-named definers))
                 (when (> (count definers) most-named) ", and more") ".")))))))

(defn- take-repl-output [state {:keys [tab id input out err value note] namespace-name :ns :as reply}]
  (let [{:keys [origin result-key path] request-ns :ns} (get-in state (conj (session-path tab) :pending id))
        words (set (:status reply))
        hint (when err (unresolved-hint state path request-ns err))
        moved? (and (= :pane origin) (not (string/blank? namespace-name)) (not= namespace-name (:ns (session state tab))))]
    (cond-> state
      note (with-log tab :info note id)
      input (with-log tab :input (str (prompt namespace-name) input) id)
      out (with-log tab :out out id)
      err (with-log tab :err err id)
      hint (with-log tab :info hint id)
      value (with-log tab :value value id)
      moved? (update-in (session-path tab) assoc
                        :ns namespace-name
                        :ns-path (:path (clojure-file (page-meant state path namespace-name))))
      (contains? words "namespace-not-found")
      (with-log tab :err (str "The REPL has not loaded " (or request-ns "that namespace") " yet. Load its file first.") id)
      (contains? words "interrupted") (with-log tab :info "Interrupted." id)
      (and result-key (= id (get-in state [:inline-results result-key :id])))
      (update-in [:inline-results result-key] answered-result reply words)
      (contains? words "done") (update-in (conj (session-path tab) :pending) dissoc id))))

(defn- take-shell-status [state {:keys [tab status label cwd message terminal?]}]
  (let [state (ensure-tab state tab :shell)
        previous (:message (session state tab))]
    (cond-> (update-in state (session-path tab) merge
                       (cond-> {:status status :message message}
                         label (assoc :label label)
                         cwd (assoc :cwd cwd)
                         (some? terminal?) (assoc :terminal? terminal?)))
      (and message (not= message previous)) (with-log tab :info message nil)
      (contains? #{:closed :failed} status) (assoc-in (conj (session-path tab) :pending) {}))))

(defn- take-shell-output
  "A command typed in VS Code's own terminal shows as input."
  [state {:keys [tab id command text note exit-code done? cwd]}]
  (let [state (ensure-tab state tab :shell)]
    (cond-> state
      note (with-log tab :info note id)
      command (-> (with-log tab :input (str (shell-prompt (session state tab)) command) id)
                  (update-in (session-path tab) (fn [current]
                                                  (cond-> (assoc-in current [:pending id] {:origin :panel})
                                                    (= :ready (:status current)) (assoc :status :running)))))
      (seq text) (with-log tab :out text id)
      (and done? exit-code (not (zero? exit-code))) (with-log tab :info (str "Exited with code " exit-code ".") id)
      cwd (assoc-in (conj (session-path tab) :cwd) cwd)
      done? (update-in (session-path tab) (fn [current]
                                            (let [remaining (dissoc (:pending current) id)]
                                              (cond-> (assoc current :pending remaining)
                                                (and (= :running (:status current)) (empty? remaining)) (assoc :status :ready))))))))

(defn- take-terminals [state {:keys [terminals calva?]}]
  (update state :repl assoc :terminals (vec terminals) :calva? (boolean calva?)))

;; The pane's place and size

(defn valid-geometry [geometry]
  (when (and (map? geometry) (every? #(number? (get geometry %)) [:left :top :width :height]))
    (select-keys geometry [:left :top :width :height])))

(defn shown-geometry
  "The flipped UI has one of its own. nil until the viewer moves the pane."
  [{:keys [repl ui-flipped?]}]
  (if ui-flipped? (:left-geometry repl) (:geometry repl)))

(defn- save-geometry [{:keys [ui-flipped?] :as state} geometry]
  (if-let [kept (valid-geometry geometry)]
    (changed (assoc-in state [:repl (if ui-flipped? :left-geometry :geometry)] kept)
             (send-effect :view/save-preference {:key (if ui-flipped? :left-repl-geometry :repl-geometry) :value kept}))
    (unchanged state)))

;; Handlers

(def handlers
  {:toggle-repl toggle-repl
   :repl-new-tab (fn [state kind & [terminal-id]]
                   (case kind
                     :shell (new-shell-tab state terminal-id)
                     :calva (new-repl-tab state :calva)
                     (new-repl-tab state)))
   :pin-session pin-session
   :repl-select-tab select-tab
   :repl-close-tab close-tab
   :repl-menu toggle-menu
   :repl-connect connect-shown
   :repl-disconnect disconnect-shown
   :repl-submit submit
   :repl-interrupt interrupt
   :interrupt-evaluations interrupt-evaluations
   :repl-clear clear-log
   :repl-load-following load-following
   :save-repl-geometry save-geometry
   :evaluate evaluate})

(def message-handlers
  {:host/repl-status (quietly take-repl-status)
   :host/repl-output (quietly take-repl-output)
   :host/shell-status (quietly take-shell-status)
   :host/shell-output (quietly take-shell-output)
   :host/terminals (quietly take-terminals)
   :host/evaluate take-evaluation})
