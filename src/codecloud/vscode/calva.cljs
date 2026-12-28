(ns codecloud.vscode.calva
  "A REPL tab joined to Calva's REPL, sharing its session. Functions take
  {:calva :api :root-directory :post! :read-text :interrupt-all!}."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.io.files :as files]
            [codecloud.io.nrepl :as nrepl]
            [codecloud.io.task :as task]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.protocol :as protocol]
            [goog.object :as gobj]))

(def ^:private who
  "Calva's output window names CodeCloud's evaluations this."
  "CodeCloud")

(def ^:private interrupted-error
  "How Calva reports an evaluation it stopped."
  "Evaluation was interrupted")

(defn create
  ":requests is {request nrepl-message-id}, and :interrupted holds the
  requests asked to stop."
  []
  (atom {:subscriptions {} :mirrored 0 :joined? false :requests {} :interrupted #{}}))

(defn running? [calva]
  (boolean (seq (:requests @calva))))

(defn- post-status! [{:keys [post!]} status message]
  (post! (protocol/message :host/repl-status {:status status :message message :via :calva})))

(defn- post-output! [{:keys [post!]} fields]
  (post! (protocol/message :host/repl-output fields)))

(defn- calva-sessions
  "[{:key :type :routed?}], or nil when Calva can't list them."
  [^js api]
  (when (fn? (some-> api .-repl .-listSessions))
    (mapv (fn [^js session]
            {:key (.-replSessionKey session) :type (.-replType session) :routed? (boolean (.-currentRoutedTarget session))})
          (array-seq (.listSessions (.-repl api))))))

(defn- session-key
  "The session Calva would use for code from `path`, or nil to let it choose."
  [sessions path]
  (let [path (str path)
        session-type (cond (string/ends-with? path ".cljs") "cljs"
                           (string/ends-with? path ".clj") "clj")
        matching (filter #(= session-type (:type %)) sessions)]
    (when session-type
      (:key (or (first (filter :routed? matching)) (first matching))))))

(defn- joined-message [sessions]
  (case (count sessions)
    0 "Calva's REPL"
    1 (str "Calva's REPL, session " (:key (first sessions)))
    (str "Calva's REPL, sessions " (collections/spoken-list (map :key sessions)))))

;; Following Calva

(defn- mirror!
  "Code Calva evaluated opens a request of its own."
  [{:keys [calva] :as context} ^js message]
  (let [category (.-category message)
        mirrored (:mirrored (if (= "evaluatedCode" category) (swap! calva update :mirrored inc) @calva))
        id (str "calva-" mirrored)
        text (str (.-text message))]
    (case category
      "evaluatedCode" (post-output! context {:id id :input (string/trim text) :ns (.-ns message)})
      "evaluationResults" (post-output! context {:id id :value (string/trim text) :ns (.-ns message)})
      "evaluationOutput" (post-output! context {:id id :out text})
      "evaluationErrorOutput" (post-output! context {:id id :err text})
      nil)))

(defn- subscribe!
  "Once for each tab."
  [{:keys [calva ^js api]} event listener]
  (let [^js calva-repl (some-> api .-repl)
        subscribe (some-> calva-repl (gobj/get event))]
    (when (and (fn? subscribe) (not (contains? (:subscriptions @calva) event)))
      (swap! calva assoc-in [:subscriptions event] (.call subscribe calva-repl listener)))))

(defn- unsubscribe! [{:keys [calva]}]
  (doseq [[_event ^js subscription] (:subscriptions @calva)]
    (.dispose subscription))
  (swap! calva assoc :subscriptions {}))

(declare connect!)

(defn- follow-calva!
  "Shows what Calva evaluates elsewhere, and joins or leaves as Calva does."
  [{:keys [calva api] :as context}]
  (subscribe! context "onOutputLogged"
              (fn [^js message]
                (when-not (= who (.-who message))
                  (mirror! context message))))
  (subscribe! context "onSessionsChanged"
              (fn [_event]
                (let [found (calva-sessions api)
                      joined? (:joined? @calva)]
                  (cond
                    (and joined? found (empty? found))
                    (do (swap! calva assoc :joined? false)
                        (post-status! context :disconnected "Calva's REPL disconnected. The tab joins it again when Calva connects."))

                    (and (not joined?) (seq found))
                    (connect! context))))))

;; Joining

(defn connect!
  "From then on the tab follows Calva."
  [{:keys [calva api] :as context}]
  (if (nil? api)
    (post-status! context :failed "Calva is not installed, or did not start.")
    (let [found (calva-sessions api)]
      (follow-calva! context)
      (if (and found (empty? found))
        (post-status! context :failed "Calva has no REPL connected yet. Jack in or connect with Calva, and the tab joins it.")
        (do (swap! calva assoc :joined? true)
            (post-status! context :connected (joined-message found)))))))

(defn announce!
  "For a reloaded view."
  [{:keys [calva] :as context}]
  (when (:joined? @calva)
    (connect! context)))

(defn close!
  "Calva's REPL stays as it is."
  [{:keys [calva] :as context}]
  (unsubscribe! context)
  (swap! calva assoc :joined? false)
  (post-status! context :disconnected "Left Calva's REPL."))

;; Evaluating

(defn- send-request!
  "Joins Calva's REPL first if needed."
  [{:keys [calva] :as context} id start!]
  (when-not (:joined? @calva)
    (connect! context))
  (if (:joined? @calva)
    (do (swap! calva assoc-in [:requests id] nil)
        (start!))
    (post-output! context {:id id :status ["done" "not-connected"]})))

(defn- end! [{:keys [calva] :as context} id fields]
  (swap! calva #(-> % (update :requests dissoc id) (update :interrupted disj id)))
  (post-output! context (assoc fields :id id)))

(defn- interrupted? [{:keys [calva]} id]
  (contains? (:interrupted @calva) id))

(defn- evaluated
  "Resolves to {:value :ns} or {:error}, with :unjoined? once Calva is gone."
  [{:keys [calva ^js api] :as context} id code namespace-name {:keys [path file line column]}]
  (if-not (some-> api .-repl)
    (task/resolved {:error "Calva is not running." :unjoined? true})
    (let [^js calva-repl (.-repl api)
          message-id (str "codecloud-" (random-uuid))
          output #js {:stdout #(post-output! context {:id id :out %})
                      :stderr #(post-output! context {:id id :err %})}
          chosen-session (session-key (calva-sessions api) path)
          options (cond-> {:ns namespace-name :who who :output output
                           :nReplOptions (cond-> {:id message-id}
                                           file (assoc :file file :line line :column column))}
                    chosen-session (assoc :sessionKey chosen-session))]
      (swap! calva assoc-in [:requests id] message-id)
      (-> (if (fn? (.-evaluate calva-repl))
            (.evaluate calva-repl code (clj->js options))
            (.evaluateCode calva-repl chosen-session code namespace-name output))
          (task/then (fn [^js result]
                       (if (.-error result)
                         {:error (str (.-error result))}
                         {:value (not-empty (str (.-result result))) :ns (.-ns result)})))
          (task/recover (fn [^js error]
                          {:error (task/error-text error) :unjoined? true}))))))

(defn- finish! [{:keys [calva] :as context} id {:keys [value error unjoined?] result-ns :ns}]
  (cond
    (or (interrupted? context id) (= interrupted-error error)) (end! context id {:status ["done" "interrupted"]})
    unjoined? (do (swap! calva assoc :joined? false)
                  (post-status! context :disconnected error)
                  (end! context id {:status ["done" "not-connected"]}))
    error (end! context id {:ex error :status ["done" "eval-error"]})
    :else (end! context id (cond-> {:status ["done"]} value (assoc :value value :ns result-ns)))))

(defn- missing-namespace?
  "Calva gives neither a value nor an error in a namespace the REPL hasn't loaded."
  [{:keys [value error]} code]
  (and (nil? value) (nil? error) (boolean (seq (forms-state/read-forms (editing-state/text-lines code))))))

(defn- load-ns-form-then!
  "Ends request `id` when the form fails, or the file names another namespace."
  [{:keys [read-text root-directory] :as context} {:keys [id path] namespace-name :ns} continue!]
  (let [end-unloaded! #(end! context id {:status ["done" "namespace-not-found"]})]
    (-> (read-text path)
        (task/then
         (fn [text]
           (if-let [{ns-code :code :keys [line column]} (some-> text (repl-state/ns-form namespace-name))]
             (do (post-output! context {:id id :note (repl-state/ns-form-note namespace-name path)})
                 (task/then (evaluated context id ns-code (repl-state/default-namespace path)
                                       {:path path :file (files/absolute-path root-directory path) :line line :column column})
                            (fn [{:keys [error] :as outcome}]
                              (if (or error (interrupted? context id)) (finish! context id outcome) (continue!)))))
             (end-unloaded!))))
        (task/recover (fn [_error] (end-unloaded!))))))

(defn evaluate!
  "Runs again after the file's ns form when the REPL hasn't loaded the namespace."
  [{:keys [root-directory] :as context} {:keys [id code path line column] :as message}]
  (let [namespace-name (if (string/blank? (:ns message)) (repl-state/default-namespace path) (:ns message))
        place (cond-> {:path path}
                (and path line) (assoc :file (files/absolute-path root-directory path) :line line :column column))
        run-code #(evaluated context id code namespace-name place)]
    (send-request! context id
                   (fn []
                     (task/then (run-code)
                                (fn [outcome]
                                  (cond
                                    (or (interrupted? context id) (not (missing-namespace? outcome code))) (finish! context id outcome)
                                    path (load-ns-form-then! context {:id id :ns namespace-name :path path}
                                                             #(task/then (run-code) (fn [retried] (finish! context id retried))))
                                    :else (end! context id {:status ["done" "namespace-not-found"]}))))))))

(defn load-file!
  "With the view's text, form by form."
  [context {:keys [path] :as message}]
  (evaluate! context (assoc message :ns (repl-state/default-namespace path) :line 1 :column 1)))

(defn load-files!
  "With VS Code's texts. Stops at the first that fails."
  [{:keys [read-text root-directory] :as context} {:keys [id paths]}]
  (letfn [(load-next! [remaining loaded]
            (if-let [file-path (first remaining)]
              (-> (read-text file-path)
                  (task/then
                   (fn [text]
                     (cond
                       (interrupted? context id)
                       (finish! context id {})

                       (nil? text)
                       (end! context id {:err (str "Could not read " file-path ".\n") :status ["done" "eval-error"]})

                       :else
                       (task/then (evaluated context id (repl-state/file-code file-path text) (repl-state/default-namespace file-path)
                                             {:path file-path :file (files/absolute-path root-directory file-path)
                                              :line 1 :column 1})
                                  (fn [{:keys [error] :as outcome}]
                                    (if (or error (interrupted? context id))
                                      (finish! context id outcome)
                                      (do (post-output! context {:id id :note (str "Loaded " file-path)})
                                          (load-next! (rest remaining) (inc loaded)))))))))
                  (task/recover (fn [^js error]
                                  (end! context id {:err (str (.-message error) "\n") :status ["done" "eval-error"]}))))
              (end! context id {:value (str "Loaded " loaded (if (= 1 loaded) " file" " files")) :status ["done"]})))]
    (send-request! context id #(load-next! paths 0))))

;; Stopping

(defn- server-addresses
  "[{:host :port}], as far as Calva tells."
  [^js api]
  (when (fn? (some-> api .-repl .-listConnections))
    (keep (fn [^js connection]
            (when (and (.-host connection) (.-port connection))
              {:host (.-host connection) :port (.-port connection)}))
          (array-seq (.listConnections (.-repl api))))))

(defn- stop-on-server!
  "Resolves once every session answered, or after `patience` milliseconds."
  [address message-ids]
  (let [patience 3000]
    (-> (nrepl/connect (assoc address :answer-milliseconds patience))
        (task/then
         (fn [connection]
           (js/Promise.
            (fn [fulfill _reject]
              (let [done! (fn [] (nrepl/close! connection) (fulfill nil))
                    timer (js/setTimeout done! patience)
                    finished! (fn [] (js/clearTimeout timer) (done!))]
                (nrepl/request! connection {:op "ls-sessions"}
                                (fn [{:keys [sessions] :as reply}]
                                  (when (nrepl/done? reply)
                                    (let [asks (for [session sessions message-id message-ids] [session message-id])
                                          unanswered (atom (count asks))]
                                      (when (empty? asks) (finished!))
                                      (doseq [[session message-id] asks]
                                        (nrepl/request! connection {:op "interrupt" :session session :interrupt-id message-id}
                                                        (fn [answer]
                                                          (when (and (nrepl/done? answer) (zero? (swap! unanswered dec)))
                                                            (finished!))))))))))))))
        (task/recover (fn [_error] nil)))))

(defn interrupt!
  "Asks the servers first, by message id. Calva's own command checks the
  JVM in the busy session, and would wait."
  [{:keys [calva api interrupt-all!]}]
  (let [{:keys [requests]} @calva]
    (when (seq requests)
      (swap! calva update :interrupted into (keys requests))
      (-> (task/all (map #(stop-on-server! % (keep val requests)) (server-addresses api)))
          (task/then (fn [_] (interrupt-all!)))))))
