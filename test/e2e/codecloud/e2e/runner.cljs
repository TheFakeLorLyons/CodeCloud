(ns codecloud.e2e.runner
  "Runs the jobs in lanes, longest first. A failed job runs again alone at
  the end, and a pass then is reported as FLAKY."
  (:refer-clojure :exclude [run!])
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [clojure.edn :as edn]
            [clojure.string :as string]
            [codecloud.e2e.jobs :as jobs]
            [codecloud.e2e.prepare :as prepare]
            [codecloud.e2e.process :as process]
            [promesa.core :as p]))

(defn- memory-gigabytes []
  (/ (os/totalmem) (* 1024 1024 1024)))

(defn lanes
  "Jobs at once by default. Drawing in software spreads each job over every
  core, so past four jobs more only contend; with a GPU a job takes about
  one physical core. Each job holds about a gigabyte and a half."
  [gpu?]
  (let [logical-cores (count (os/cpus))
        most-in-software 4
        gigabytes-per-job 1.5]
    (max 2 (min (if gpu?
                  (js/Math.floor (/ logical-cores 2))
                  (min most-in-software (js/Math.floor (/ logical-cores 4))))
                (js/Math.floor (/ (memory-gigabytes) gigabytes-per-job))))))

(defn- durations-file []
  (path/join (prepare/cache-directory) "durations.edn"))

(defn- remembered-durations []
  (try
    (edn/read-string (str (fs/readFileSync (durations-file) "utf8")))
    (catch :default _ {})))

(defn- longest-first [selected]
  (vec (sort-by (juxt (comp - :estimate) :name) selected)))

(defn- shard
  "The `index`th of `shard-count` sets of equal work. It weighs the table's
  estimates alone, so every machine of a sharded run deals the same sets."
  [selected index shard-count]
  (let [sets (reduce (fn [sets job]
                       (let [lightest (apply min-key #(reduce + (map :estimate (get sets %))) (range shard-count))]
                         (update sets lightest conj job)))
                     (vec (repeat shard-count []))
                     (longest-first selected))]
    (get sets (dec index))))

(defn- named? [names job]
  (some (fn [wanted]
          (if (string/ends-with? wanted "*")
            (string/starts-with? (:name job) (subs wanted 0 (dec (count wanted))))
            (= wanted (:name job))))
        names))

(defn select-jobs
  "The jobs a run's options pick, each estimated by its time in this
  machine's last run when there was one."
  [{:keys [only skip shard-index shard-count]}]
  (let [remembered (remembered-durations)]
    (->> (cond-> jobs/jobs
           only (->> (filterv #(named? only %)))
           skip (->> (remove #(named? skip %)) vec)
           shard-count (shard shard-index shard-count))
         (mapv #(assoc % :estimate (get remembered (:name %) (:estimate %)))))))

(defn- job-command [{:keys [command driver]} root]
  (cond
    (and command (= "clojure" (first command)) process/windows?)
    ["powershell" ["-NoProfile" "-Command" (string/join " " command)]]
    command [(first command) (rest command)]
    :else ["node" [(path/join root "node_modules" "nbb" "cli.js")
                   "--classpath" (path/join root "test" "e2e")
                   (path/join root "test" "e2e" "drivers" driver)]]))

(defn- read-result [result-file]
  (try
    (edn/read-string (str (fs/readFileSync result-file "utf8")))
    (catch :default _ nil)))

(defn- test-tally
  "What the last clojure.test summary in `log-file` counted, or nil."
  [log-file]
  (try
    (when-let [[_ tests assertions] (last (re-seq #"Ran (\d+) tests containing (\d+) assertions"
                                                  (str (fs/readFileSync log-file "utf8"))))]
      (str tests " tests, " assertions " assertions"))
    (catch :default _ nil)))

(defn- run-job! [{:keys [root run-directory keep? environment]} job attempt]
  (let [suffix (if (= :retry attempt) "-alone" "")
        work-directory (path/join run-directory "work" (str (:name job) suffix))
        log-file (path/join run-directory (str (:name job) suffix ".log"))
        result-file (path/join run-directory (str (:name job) suffix ".result.edn"))
        [command arguments] (job-command job root)]
    (fs/mkdirSync work-directory #js {:recursive true})
    (p/let [{:keys [code seconds timed-out?]}
            (process/run command arguments
                         {:cwd root
                          :log-file log-file
                          :timeout-seconds (:timeout job 600)
                          :env (merge environment
                                      {"CODECLOUD_E2E_ROOT" root
                                       "CODECLOUD_E2E_WORK" work-directory
                                       "CODECLOUD_E2E_RESULT" result-file
                                       "CODECLOUD_E2E_SHOTS" (path/join run-directory "shots")})})
            result (read-result result-file)
            _ (when-not keep? (process/delete! work-directory))]
      {:name (:name job) :code code :seconds seconds :timed-out? timed-out?
       :tally (if result (str (:checks result) " checks") (test-tally log-file))
       :failed (:failed result)})))

(defn- result-line [{job-name :name :keys [code seconds tally failed timed-out?]}]
  (str (if (zero? code) "pass  " "FAIL  ") job-name "  " seconds "s"
       (when tally (str "  " tally))
       (when (seq failed) (str "  failed: " (string/join "; " failed)))
       (when timed-out? "  timed out")))

(defn- pool!
  "Runs `queue` up to `lanes` at a time, and `one-at-a-time?` jobs one
  after another: VS Code windows on one desktop share the keyboard's focus."
  [queue lane-count run-one one-at-a-time?]
  (let [pending (atom queue)
        finished (atom [])
        alone-running? (atom false)
        total (count queue)
        wait-milliseconds 1000
        take-job! (fn []
                    (when-let [job (first (remove #(and @alone-running? (one-at-a-time? %)) @pending))]
                      (swap! pending (fn [jobs] (vec (remove #(identical? job %) jobs))))
                      (when (one-at-a-time? job) (reset! alone-running? true))
                      job))]
    (p/let [_ (p/all (for [_ (range (min lane-count (max 1 total)))]
                       (p/loop []
                         (when (seq @pending)
                           (if-let [job (take-job!)]
                             (p/let [result (run-one job)]
                               (when (one-at-a-time? job) (reset! alone-running? false))
                               (swap! finished conj result)
                               (println (result-line result))
                               (p/recur))
                             (p/do (p/delay wait-milliseconds)
                                   (p/recur)))))))]
      @finished)))

(defn- verdict [{:keys [code retry]}]
  (cond
    (zero? code) "pass"
    (and retry (zero? (:code retry))) "FLAKY"
    :else "FAIL"))

(defn- summary [results seconds]
  (let [width (apply max 8 (map (comp count :name) results))
        lines (map (fn [{job-name :name :keys [seconds tally retry] :as result}]
                     (str (.padEnd (verdict result) 6) " " (.padEnd job-name (+ 2 width)) (.padStart (str seconds "s") 6)
                          (when tally (str "  " tally))
                          (when retry (str "  (alone: " (if (zero? (:code retry)) "pass" "fail") ", " (:seconds retry) "s)"))))
                   (sort-by :name results))
        counts (frequencies (map verdict results))
        duration (if (< seconds 90)
                   (str (js/Math.round seconds) " seconds")
                   (str (js/Math.round (/ seconds 60)) " minutes"))]
    (string/join "\n" (concat lines
                              [""
                               (str (get counts "pass" 0) " passed, " (get counts "FLAKY" 0) " flaky, "
                                    (get counts "FAIL" 0) " failed, in " duration)]))))

(defn- remember-durations! [results]
  (fs/writeFileSync (durations-file)
                    (pr-str (merge (remembered-durations)
                                   (into {} (map (juxt :name :seconds)) (filter #(zero? (:code %)) results))))))

(defn- stop-on-interrupt!
  "Each job runs in a process group of its own, which Ctrl+C does not reach."
  []
  (let [grace-milliseconds 10000
        interrupted-code 130]
    (doseq [signal ["SIGINT" "SIGTERM"]]
      (.once js/process signal
             (fn []
               (println "\nStopping the jobs running...")
               (process/stop-all! grace-milliseconds)
               (js/setTimeout #(.exit js/process interrupted-code) (+ grace-milliseconds 1000)))))))

(defn run!
  "Runs `queue` and resolves to the process's exit code. `desktop?` says
  VS Code opens its windows on the desktop."
  [{:keys [run-directory desktop?] lane-count :lanes :as context} queue]
  (stop-on-interrupt!)
  (p/let [started (js/Date.now)
          _ (println (str "Running " (count queue) " jobs, " lane-count " at a time, on "
                          (count (os/cpus)) " cores, " (js/Math.round (memory-gigabytes)) " GB"))
          one-at-a-time? (fn [job] (and desktop? (contains? (:needs job) :vscode)))
          first-pass (pool! (longest-first queue) lane-count #(run-job! context % :first) one-at-a-time?)
          jobs-by-name (into {} (map (juxt :name identity)) queue)
          retries (reduce (fn [chain {job-name :name}]
                            (p/then chain (fn [done]
                                            (p/let [retry (run-job! context (get jobs-by-name job-name) :retry)]
                                              (println (str "again alone: " (result-line retry)))
                                              (assoc done job-name retry)))))
                          (p/resolved {})
                          (remove #(zero? (:code %)) first-pass))
          results (mapv #(if-let [retry (get retries (:name %))] (assoc % :retry retry) %) first-pass)
          text (summary results (/ (- (js/Date.now) started) 1000))]
    (remember-durations! first-pass)
    (fs/writeFileSync (path/join run-directory "summary.txt") (str text "\n"))
    (fs/writeFileSync (path/join run-directory "results.edn") (pr-str results))
    (println (str "\n" text "\nLogs: " run-directory))
    (if (some #(= "FAIL" (verdict %)) results) 1 0)))
