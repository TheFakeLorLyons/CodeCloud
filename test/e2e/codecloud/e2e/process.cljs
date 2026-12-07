(ns codecloud.e2e.process
  "Child processes, each in a group of its own outside Windows, so a kill
  ends everything a process started."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["net" :as net]
            [clojure.string :as string]
            [promesa.core :as p]))

(def windows? (= "win32" js/process.platform))

(defn- executable
  "Windows runs npm's tools through .cmd files."
  [command]
  (if (and windows? (contains? #{"npx" "npm"} command)) (str command ".cmd") command))

(defn- quoted-for-cmd
  "A word as cmd.exe reads it whole; Node passes a .cmd file's arguments
  through cmd.exe unquoted."
  [word]
  (if (re-find #"[\s&()^|<>\"]" word)
    (str "\"" (string/replace word "\"" "\"\"") "\"")
    word))

(defn free-port []
  (p/create
   (fn [fulfill reject]
     (let [server (net/createServer)]
       (.on server "error" reject)
       (.listen server 0 "127.0.0.1"
                (fn []
                  (let [port (.-port (.address server))]
                    (.close server (fn [] (fulfill port))))))))))

(defn kill-tree!
  "Kills `child` and everything it started, resolving once it has exited
  or ten seconds have passed."
  [^js child]
  (let [patience-milliseconds 10000]
    (p/create
     (fn [fulfill _reject]
       (if (or (nil? (some-> child .-pid)) (some? (.-exitCode child)) (some? (.-signalCode child)))
         (fulfill nil)
         (do (.once child "exit" #(fulfill nil))
             (.unref (js/setTimeout #(fulfill nil) patience-milliseconds))
             (if windows?
               (child-process/spawnSync "taskkill" #js ["/pid" (str (.-pid child)) "/T" "/F"])
               (try
                 (js/process.kill (- (.-pid child)) "SIGKILL")
                 (catch :default _
                   (try (.kill child "SIGKILL") (catch :default _ nil)))))))))))

(defonce ^:private running
  (let [children (atom #{})]
    (.once js/process "exit" (fn [] (doseq [child @children] (kill-tree! child))))
    children))

(defn delete!
  "Deletes `target`, resolving either way. Windows refuses to delete a file
  a process holds, as a process just killed may for a moment, so this
  retries."
  [target]
  (.catch (.rm (.-promises fs) target #js {:recursive true :force true :maxRetries 10 :retryDelay 200})
          (constantly nil)))

(defn- stop-tree!
  "Asks a process group to end, so a driver can close what it started, and
  kills it after `grace-milliseconds`."
  [^js child grace-milliseconds]
  (if windows?
    (kill-tree! child)
    (do (try
          (js/process.kill (- (.-pid child)) "SIGTERM")
          (catch :default _ nil))
        (js/setTimeout #(kill-tree! child) grace-milliseconds))))

(defn stop-all!
  "Stops every process started here that is still running."
  [grace-milliseconds]
  (doseq [child @running]
    (stop-tree! child grace-milliseconds)))

(defn start!
  "Starts a process whose output goes to `log-file`, to a pipe when
  `pipe-output?`, or nowhere."
  [command arguments {:keys [cwd env log-file pipe-output?]}]
  (let [output (cond log-file (fs/openSync log-file "a") pipe-output? "pipe" :else "ignore")
        spawned (executable command)
        shell? (and windows? (string/ends-with? spawned ".cmd"))
        child (child-process/spawn (if shell? (quoted-for-cmd spawned) spawned)
                                   (clj->js (if shell? (map quoted-for-cmd arguments) arguments))
                                   #js {:cwd cwd
                                        :env (js/Object.assign #js {} js/process.env (clj->js env))
                                        :detached (not windows?)
                                        :shell shell?
                                        :stdio #js ["ignore" output (if (= "pipe" output) "ignore" output)]})]
    (when (number? output) (fs/closeSync output))
    (swap! running conj child)
    (.once child "exit" #(swap! running disj child))
    child))

(defn run
  "Runs a command to its end, stopping it after `timeout-seconds`, and
  resolves to {:code :seconds :timed-out?}."
  [command arguments {:keys [timeout-seconds] :as options}]
  (p/create
   (fn [fulfill _reject]
     (let [started (js/Date.now)
           child (start! command arguments options)
           timed-out? (atom false)
           finished? (atom false)
           ;; The shell's own codes for a timeout and a missing command.
           timeout-code 124
           not-found-code 127
           grace-milliseconds 15000
           timer (js/setTimeout (fn [] (reset! timed-out? true) (stop-tree! child grace-milliseconds))
                                (* 1000 (or timeout-seconds 900)))
           finish (fn [code]
                    (when (compare-and-set! finished? false true)
                      (js/clearTimeout timer)
                      (fulfill {:code (if @timed-out? timeout-code (or code 1))
                                :seconds (js/Math.round (/ (- (js/Date.now) started) 1000))
                                :timed-out? @timed-out?})))]
       (.on child "error" (fn [_error] (finish not-found-code)))
       (.on child "exit" (fn [code _signal] (finish code)))))))
