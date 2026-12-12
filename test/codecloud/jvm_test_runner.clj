(ns codecloud.jvm-test-runner
  "Runs every *_test.cljc namespace on the JVM, beside test-runner on Node.
  Namespaces run side by side, so one that changes state others read marks
  itself (ns ^:serial ...) and runs alone. When chasing a failure that may
  depend on what else is running, add --serial after -M:test-jvm."
  (:require [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.test :as test])
  (:import [java.util.concurrent ExecutorService Executors Future]))

(defn- test-namespaces []
  (let [root (.toPath (io/file "test"))]
    (->> (file-seq (io/file "test"))
         (filter #(string/ends-with? (.getName ^java.io.File %) "_test.cljc"))
         (map #(-> (str (.relativize root (.toPath ^java.io.File %)))
                   (string/replace #"\.cljc$" "")
                   (string/replace #"[\\/]" ".")
                   (string/replace "_" "-")
                   symbol))
         sort)))

(defn- new-executor
  "Virtual threads where the JDK has them (21 and later), else a thread a
  core. Looked up by name so that older JDKs can still load this file."
  ^ExecutorService []
  (try
    (clojure.lang.Reflector/invokeStaticMethod Executors "newVirtualThreadPerTaskExecutor" (object-array 0))
    (catch Exception _no-virtual-threads
      (Executors/newFixedThreadPool (.availableProcessors (Runtime/getRuntime))))))

(defn- run-namespace
  "Output is held back so that namespaces running together do not interleave."
  [namespace-name]
  (let [output (java.io.StringWriter.)]
    (binding [*out* output
              test/*test-out* output]
      (let [counters (test/test-ns namespace-name)]
        {:counters counters :output (str output)}))))

(defn- report-run!
  "A reducing step over what `run-namespace` returns."
  [totals {:keys [counters output]}]
  (print output)
  (flush)
  (merge-with + totals counters))

(defn- run-concurrently!
  "Reports in the order given, whatever order the namespaces finish in."
  [namespaces]
  (let [executor (new-executor)]
    (try
      (let [pending-runs (mapv (fn [namespace-name]
                                 (let [run-task (bound-fn [] (run-namespace namespace-name))]
                                   ;; Hinted here, as a hint on the bound-fn form is lost and
                                   ;; submit would take it for a Runnable, returning nil.
                                   (.submit executor ^Callable run-task)))
                               namespaces)]
        (reduce (fn [totals ^Future pending-run] (report-run! totals (.get pending-run)))
                {}
                pending-runs))
      (finally (.shutdown executor)))))

(defn- runs-alone? [namespace-name]
  (boolean (:serial (meta (the-ns namespace-name)))))

(defn- run-all!
  "Stands in for clojure.test/run-tests. The namespaces that run alone come
  last, once nothing else is running."
  [namespaces serial?]
  (let [{alone true shared false} (group-by (if serial? (constantly true) runs-alone?) namespaces)]
    (reduce (fn [totals namespace-name] (report-run! totals (run-namespace namespace-name)))
            (run-concurrently! shared)
            alone)))

(defn -main [& arguments]
  (let [namespaces (test-namespaces)]
    ;; Loading stays on this thread: require is not safe to call from several.
    (apply require namespaces)
    (let [{:keys [fail error] :as totals} (run-all! namespaces (some #{"--serial"} arguments))]
      (test/do-report (assoc totals :type :summary))
      (shutdown-agents)
      (System/exit (if (zero? (+ fail error)) 0 1)))))
