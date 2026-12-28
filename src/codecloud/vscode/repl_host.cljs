(ns codecloud.vscode.repl-host
  "A REPL tab's connection to the project's nREPL server. Functions take
  {:repl :root-directory :post! :read-text}."
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.nrepl :as nrepl]
            [codecloud.io.task :as task]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.protocol :as protocol]))

(def ^:private port-files
  "Of nREPL, Leiningen, nbb, and shadow-cljs."
  [".nrepl-port" ".shadow-cljs/nrepl.port"])

(def ^:private local-hosts
  "Servers bind to either loopback."
  ["127.0.0.1" "::1"])

(defn create []
  (atom {:connection nil :opening nil :attempt 0 :pending #{} :closing? false}))

;; Finding the server

(defn- read-port [file-path]
  (task/then (files/read-text file-path)
             (fn [text]
               (let [highest-port 65535
                     port (some->> text string/trim (re-matches #"\d{1,5}") js/parseInt)]
                 (when (and port (<= 1 port highest-port)) port)))))

(defn- folders-upward [directory]
  (let [parent (path/dirname directory)]
    (cons directory (when (not= parent directory) (lazy-seq (folders-upward parent))))))

(defn- find-port
  "Resolves to {:port :port-file}, the nearest at or above `directory`, or nil."
  [directory]
  (letfn [(search [candidates]
            (if-let [candidate (first candidates)]
              (task/then (read-port candidate)
                         (fn [port] (if port {:port port :port-file candidate} (search (rest candidates)))))
              (task/resolved nil)))]
    (search (for [folder (folders-upward directory)
                  port-file port-files]
              (path/join folder port-file)))))

;; Telling the view

(defn- post-status! [{:keys [post!]} status fields]
  (post! (protocol/message :host/repl-status (assoc fields :status status))))

(defn- post-output!
  "Some servers print a whole stack into an exception, so only its first line goes."
  [{:keys [post!]} {:keys [value status] :as reply}]
  (let [longest-description 200
        description (some-> (:ex reply) string/split-lines first)]
    (post! (protocol/message :host/repl-output
                             (cond-> (select-keys reply [:id :out :err :value :ns :status :note])
                               description (assoc :ex (subs description 0 (min longest-description (count description))))
                               (and value (some #{"nrepl.middleware.print/truncated"} status)) (assoc :value (str value " …")))))))

(defn- runtime-label
  "Such as Clojure 1.12.0, or nil."
  [versions]
  (some (fn [[version-key runtime]]
          (when-let [{:keys [version-string]} (get versions version-key)]
            (if (re-find #"^\d" (str version-string)) (str runtime " " version-string) runtime)))
        [[:clojure "Clojure"] [:babashka "Babashka"] [:nbb "nbb"] [:nbb-nrepl "nbb"] [:clojurescript "ClojureScript"]]))

(defn- missing-text [root-directory]
  (str "No nREPL port file in " (path/basename root-directory) " or a folder above it. "
       "Start an nREPL server there, or type its port and press Enter."))

(defn- failure-text [^js error {:keys [port port-file]}]
  (let [named-by (when port-file (str ", which " (path/basename port-file) " names"))]
    (case (.-code error)
      "ECONNREFUSED" (str "Nothing answers on port " port named-by ". Start the nREPL server, or type another port.")
      "NREPL_SILENT" (str "What answers on port " port " does not speak nREPL.")
      (str "Could not reach port " port named-by ": " (.-message error)))))

(defn- namespace-habits
  "nbb runs code in the namespace of its last ns form, whatever the request says."
  [versions]
  (if (some #(contains? versions %) [:nbb :nbb-nrepl])
    {:honors-ns? false :switches-by-ns-form? true}
    {}))

(defn- announce-connected!
  "Waits a moment for the server to say what it runs. Resolves to the connection."
  [{:keys [repl] :as context} connection port]
  (js/Promise.
   (fn [fulfill _reject]
     (let [patience-milliseconds 1500
           announced? (atom false)
           announce! (fn [label]
                       (when-not @announced?
                         (reset! announced? true)
                         (when (identical? connection (:connection @repl))
                           (post-status! context :connected {:port port :message (str (or label "nREPL") " on port " port)}))
                         (fulfill connection)))]
       (js/setTimeout #(announce! nil) patience-milliseconds)
       (nrepl/request! connection {:op "describe"}
                       (fn [{:keys [versions] :as reply}]
                         (when versions
                           (swap! repl merge (namespace-habits versions)))
                         (when (or versions (nrepl/done? reply))
                           (announce! (runtime-label versions)))))))))

;; Connecting

(defn- closed! [{:keys [repl] :as context} connection]
  (when (identical? connection (:connection @repl))
    (let [deliberate? (:closing? @repl)]
      (swap! repl assoc :connection nil :pending #{} :closing? false :current-ns nil)
      (post-status! context :disconnected {:port (:port connection)
                                           :message (if deliberate? "Disconnected." "The REPL server closed the connection.")}))))

(defn- connect-any
  "Resolves to a connection to the first host that takes one. Rejects with
  the first refusal."
  [hosts port callbacks]
  (task/recover (nrepl/connect (assoc callbacks :host (first hosts) :port port))
                (fn [^js error]
                  (if (and (next hosts) (= "ECONNREFUSED" (.-code error)))
                    (task/recover (connect-any (next hosts) port callbacks)
                                  (fn [^js later-error]
                                    (task/rejected (if (= "ECONNREFUSED" (.-code later-error)) later-error error))))
                    (task/rejected error)))))

(defn- take-connection!
  "Only for `connect-to!`. Attempts can overlap, so one overtaken by a
  newer attempt closes its connection and rejects."
  [{:keys [repl] :as context} connection port latest-attempt?]
  (if (latest-attempt?)
    (let [previous-connection (:connection @repl)]
      (swap! repl assoc
             :connection connection
             :known-namespaces #{}
             :current-ns nil
             :honors-ns? nil
             :switches-by-ns-form? false)
      (when previous-connection (nrepl/close! previous-connection))
      (announce-connected! context connection port))
    (do (nrepl/close! connection)
        (task/rejected (js/Error. "A newer connection took this one's place.")))))

(defn- ^:async connect-to!
  "Always dials. To reuse a connection, call `open!`. `target` is {:host
  :port}, or nil for the port file's."
  [{:keys [root-directory] :as context} target latest-attempt?]
  (try
    (let [{:keys [host port] :as server} (await (or target (find-port root-directory)))]
      (when-not server
        (throw (js/Error. (missing-text root-directory))))
      (when (latest-attempt?)
        (post-status! context :connecting {:port port :message (str "Connecting to port " port "…")}))
      (let [connection (await (task/recover
                               (connect-any (if host [host] local-hosts) port
                                            {:on-close (fn [closed-connection] (closed! context closed-connection))
                                             :on-unclaimed (fn [unclaimed-reply] (post-output! context unclaimed-reply))})
                               (fn [connect-error] (task/rejected (js/Error. (failure-text connect-error server))))))]
        (await (take-connection! context connection port latest-attempt?))))
    (catch :default attempt-error
      (when (latest-attempt?)
        (post-status! context :failed {:message (.-message ^js attempt-error)}))
      (throw attempt-error))))

(defn- ^:async forget-once-settled
  "Give callers this and not the attempt, so `open!` stops reusing it once
  it has finished."
  [repl opening-attempt]
  (try
    (await opening-attempt)
    (finally
      (swap! repl (fn [tab-state]
                    (if (identical? opening-attempt (:opening tab-state))
                      (assoc tab-state :opening nil)
                      tab-state))))))

(defn- open!
  "Resolves to the connection, opened first if needed."
  [{:keys [repl] :as context} target]
  (let [{:keys [connection opening]} @repl]
    (cond
      (and opening (nil? target)) opening
      (and connection (nil? target)) (task/resolved connection)
      :else (let [attempt (:attempt (swap! repl update :attempt inc))
                  opening-attempt (connect-to! context target #(= attempt (:attempt @repl)))]
              (swap! repl assoc :opening opening-attempt)
              (forget-once-settled repl opening-attempt)))))

(defn announce! [{:keys [repl] :as context}]
  (when-let [connection (:connection @repl)]
    (announce-connected! context connection (:port connection))))

(defn connect!
  "Without a port, takes the port file's."
  [{:keys [repl] :as context} {:keys [host port]}]
  (if (and (nil? port) (:connection @repl))
    (announce! context)
    (task/recover (open! context (when port {:host host :port port})) (fn [_error] nil))))

(defn close! [{:keys [repl] :as context}]
  (let [{:keys [connection opening]} (swap! repl update :attempt inc)]
    (cond
      connection (do (swap! repl assoc :closing? true)
                     (nrepl/close! connection))
      opening (do (swap! repl assoc :opening nil)
                  (post-status! context :disconnected {:message "Disconnected."})))))

;; Evaluating

(defn- note-namespace! [{:keys [repl]} {reported :ns}]
  (when-not (string/blank? reported)
    (swap! repl assoc :current-ns reported)))

(defn- relay! [{:keys [repl] :as context} reply]
  (note-namespace! context reply)
  (when (nrepl/done? reply)
    (swap! repl update :pending disj (:id reply)))
  (post-output! context reply))

(defn- send-request!
  "`reply-id` is the id the view knows, when that isn't `id`. Resolves to
  whether it was sent."
  ([context id start!] (send-request! context id id start!))
  ([{:keys [repl] :as context} id reply-id start!]
   (-> (open! context nil)
       (task/then (fn [connection]
                    (swap! repl update :pending conj id)
                    (start! connection)
                    true))
       (task/recover (fn [_error]
                       (post-output! context {:id reply-id :status ["done" "not-connected"]})
                       false)))))

(defn- trouble
  ":interrupted, :closed, :failed, or nil."
  [{:keys [ex status]}]
  (cond
    (some #{"interrupted"} status) :interrupted
    (some #{"connection-closed"} status) :closed
    (or ex (some #{"eval-error"} status)) :failed))

(defn- trouble-status [outcome]
  (case outcome
    :interrupted ["done" "interrupted"]
    :closed ["done" "connection-closed"]
    ["done" "eval-error"]))

(defn- passed-output!
  "Without values and the end."
  [context reply-id reply]
  (note-namespace! context reply)
  (let [output (select-keys reply [:out :err :ex])]
    (when (seq output)
      (post-output! context (assoc output :id reply-id)))))

(defn- probe-able?
  "Reads as a symbol, so code can name it."
  [namespace-name]
  (boolean (re-matches #"[^\s()\[\]{}\"';@^`~\\]+" (str namespace-name))))

(defn- request-until-done
  "Resolves to the last reply. A dropped connection arrives as a done reply
  marked connection-closed, and doesn't reject. For parts of a request the
  view follows, use `run-part!`."
  [send-with-handler! on-reply]
  (js/Promise.
   (fn [fulfill _reject]
     (send-with-handler! (fn [reply]
                           (on-reply reply)
                           (when (nrepl/done? reply)
                             (fulfill nil)))))))

(defn- ^:async namespace-known
  "Asks once per connection. A REPL that can't answer counts as knowing it."
  [{:keys [repl] :as context} namespace-name]
  (if (contains? (:known-namespaces @repl) namespace-name)
    true
    (try
      (let [probe-request {:id (str "probe-" (:probes (swap! repl update :probes (fnil inc 0))))
                           :code (str "(clojure.core/some? (clojure.core/find-ns '" namespace-name "))")}
            find-ns-answer (atom nil)
            connection (await (open! context nil))]
        (await (request-until-done (partial nrepl/evaluate! connection probe-request)
                                   (fn [{:keys [value]}] (when value (reset! find-ns-answer value)))))
        (let [known? (not= "false" @find-ns-answer)]
          (when known?
            (swap! repl update :known-namespaces (fnil conj #{}) namespace-name))
          known?))
      (catch :default _probe-error true))))

(defn- run-part!
  "For requests made of several nREPL messages. `send-part!` takes the
  connection and a reply handler. On false, the view has already heard
  request `request-id` end, so send no more parts."
  [{:keys [repl] :as context} part-id request-id send-part!]
  (js/Promise.
   (fn [fulfill _reject]
     (let [part-trouble (atom nil)
           on-reply (fn [reply]
                      (passed-output! context request-id reply)
                      (when-let [reply-trouble (trouble reply)] (reset! part-trouble reply-trouble))
                      ;; As the reply arrives, so a connection that closes
                      ;; ends the request before the view hears of it.
                      (when (nrepl/done? reply)
                        (swap! repl update :pending disj part-id)
                        (when @part-trouble
                          (post-output! context {:id request-id :status (trouble-status @part-trouble)}))
                        (fulfill (nil? @part-trouble))))]
       (task/then (send-request! context part-id request-id (fn [connection] (send-part! connection on-reply)))
                  (fn [sent?] (when-not sent? (fulfill false))))))))

(defn- ^:async load-ns-form-then!
  "Ends request `id` when the form fails, or the file names another namespace."
  [{:keys [repl read-text root-directory] :as context} {:keys [id path] namespace-name :ns} continue!]
  (let [end-unloaded! #(post-output! context {:id id :status ["done" "namespace-not-found"]})]
    (try
      (let [file-text (await (read-text path))]
        (if-let [{ns-code :code :keys [line column]} (some-> file-text (repl-state/ns-form namespace-name))]
          (let [ns-form-id (str id "-ns")
                ns-form-request {:id ns-form-id :code ns-code :file (files/absolute-path root-directory path)
                                 :line line :column column}]
            (post-output! context {:id id :note (repl-state/ns-form-note namespace-name path)})
            (when (await (run-part! context ns-form-id id
                                    (fn [connection on-reply] (nrepl/evaluate! connection ns-form-request on-reply))))
              (swap! repl update :known-namespaces (fnil conj #{}) namespace-name)
              (continue!)))
          (end-unloaded!)))
      (catch :default _load-error (end-unloaded!)))))

(defn- read-code [code]
  (forms-state/read-forms (editing-state/text-lines code)))

(defn- names-namespace? [code]
  (some? (forms-state/namespace-at (read-code code) [0 0])))

(defn- starts-in-namespace? [code by-ns-form-only?]
  (boolean (re-find (if by-ns-form-only? #"^\s*\(ns\s" #"^\s*\((?:ns|in-ns)\s") code)))

(defn- as-ns-form
  "A lone in-ns becomes an ns form, for servers that only follow those."
  [code]
  (let [forms (read-code code)
        [{:keys [kind children]}] forms
        target (forms-state/namespace-at forms [0 0])]
    (if (and (= 1 (count forms)) (= :list kind) (= "in-ns" (:text (first children))) target)
      (str "(ns " target ")")
      code)))

(defn- run-in-namespace!
  "Sends an ns form first to a server that ignores the namespace asked for."
  [{:keys [repl] :as context} connection {:keys [id] namespace-name :ns :as request} on-reply]
  (let [{:keys [honors-ns? current-ns switches-by-ns-form?]} @repl
        {:keys [code] :as request} (cond-> request switches-by-ns-form? (update :code as-ns-form))]
    (if (and namespace-name (false? honors-ns?) (not= namespace-name current-ns) (not (starts-in-namespace? code switches-by-ns-form?)))
      (nrepl/evaluate! connection {:id (str id "-switch")
                                   :code (if switches-by-ns-form? (str "(ns " namespace-name ")") (str "(in-ns '" namespace-name ")"))}
                       (fn [reply]
                         (note-namespace! context reply)
                         (when (nrepl/done? reply)
                           (nrepl/evaluate! connection request on-reply))))
      (nrepl/evaluate! connection request on-reply))))

(defn evaluate!
  "Loads the ns form first when the REPL lacks the namespace."
  [{:keys [repl root-directory] :as context} {:keys [id code path line column] :as message}]
  (let [namespace-name (when-not (string/blank? (:ns message)) (:ns message))
        note-ignored-namespace! (fn [ran-in]
                                  (swap! repl assoc :honors-ns? false)
                                  (post-output! context {:id id
                                                         :note (str "The REPL ran this in " ran-in ", not " namespace-name " as asked, "
                                                                    "since it ignores the namespace an evaluation asks for. "
                                                                    "CodeCloud moves it into the namespace first from now on.")}))
        send-code! (fn []
                     (send-request! context id
                                    (fn [connection]
                                      (let [valued? (atom false)]
                                        (run-in-namespace!
                                         context connection
                                         (cond-> {:id id :code code :ns namespace-name}
                                           (and path line) (assoc :file (files/absolute-path root-directory path)
                                                                  :line line :column column))
                                         (fn [{ran-in :ns :keys [value] :as reply}]
                                           (when (and value (not @valued?))
                                             (reset! valued? true)
                                             (when (and namespace-name (not (string/blank? ran-in)) (not= namespace-name ran-in) (not (names-namespace? code)))
                                               (note-ignored-namespace! ran-in)))
                                           (relay! context reply)))))))]
    (if (and namespace-name path (probe-able? namespace-name))
      (task/then (namespace-known context namespace-name)
                 (fn [known?] (if known? (send-code!) (load-ns-form-then! context message send-code!))))
      (send-code!))))

(defn load-file!
  "With the view's text."
  [{:keys [root-directory] :as context} {:keys [id code path]}]
  (send-request! context id
                 (fn [connection]
                   (nrepl/load-file! connection {:id id :code code :file (files/absolute-path root-directory path)}
                                     #(relay! context %)))))

(defn ^:async load-files!
  "With VS Code's texts. Stops at the first that fails."
  [{:keys [read-text root-directory] :as context} {:keys [id paths]}]
  (let [end-failed! (fn [failure-message]
                      (post-output! context {:id id :err (str failure-message "\n") :status ["done" "eval-error"]}))]
    (try
      (loop [[file-path & remaining-paths] paths
             loaded-count 0]
        (if-not file-path
          (post-output! context {:id id
                                 :value (str "Loaded " loaded-count (if (= 1 loaded-count) " file" " files"))
                                 :status ["done"]})
          (if-let [file-text (await (read-text file-path))]
            (let [part-id (str id "-" loaded-count)
                  load-request {:id part-id :code (repl-state/file-code file-path file-text)
                                :file (files/absolute-path root-directory file-path)}]
              (when (await (run-part! context part-id id
                                      (fn [connection on-reply] (nrepl/load-file! connection load-request on-reply))))
                (post-output! context {:id id :note (str "Loaded " file-path)})
                (recur remaining-paths (inc loaded-count))))
            (end-failed! (str "Could not read " file-path ".")))))
      (catch :default read-error
        (end-failed! (.-message ^js read-error))))))

(defn interrupt! [{:keys [repl] :as context}]
  (when-let [connection (:connection @repl)]
    (let [told? (atom false)]
      (doseq [id (:pending @repl)]
        (nrepl/interrupt! connection id
                          (fn [{:keys [status]}]
                            (when (and (some #{"unknown-op"} status) (not @told?))
                              (reset! told? true)
                              (post-output! context {:id id :err "This REPL cannot interrupt an evaluation.\n"}))))))))
