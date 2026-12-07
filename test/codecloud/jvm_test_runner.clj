(ns codecloud.jvm-test-runner
  "Runs every *_test.cljc namespace on the JVM, beside test-runner on Node."
  (:require [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.test :as test]))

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

(defn -main [& _]
  (let [namespaces (test-namespaces)]
    (apply require namespaces)
    (let [{:keys [fail error]} (apply test/run-tests namespaces)]
      (shutdown-agents)
      (System/exit (if (zero? (+ fail error)) 0 1)))))
