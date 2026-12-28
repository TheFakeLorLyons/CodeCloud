(ns codecloud.io.analysis-workers
  "Threads that analyze a large folder's files in parallel."
  (:require ["os" :as os]
            ["path" :as path]
            [codecloud.languages.catalog :as catalog]
            [codecloud.packed :as packed]))

(def ^js worker-threads
  ;; Required at run time, since the compiler's list of Node's modules lacks
  ;; this one.
  (js/require "worker_threads"))

(defn- thread-count [file-count]
  (let [most-threads 8
        fewest-files-each 16
        cores (if (.-availableParallelism os) (.availableParallelism os) (count (.cpus os)))]
    (min most-threads (dec cores) (quot file-count fewest-files-each))))

(defn worthwhile?
  "Whether threads beat the extension's own. One alone never does, since
  unpacking its replies costs time here."
  [file-count]
  (>= (thread-count file-count) 2))

(defn- learned-languages-text
  "The languages learned from VS Code, packed for a thread to learn."
  []
  (packed/write {:declared (vec (catalog/editor-languages))
                 :associations (mapv #(update % :regex (fn [regex] (.-source regex))) (catalog/file-associations))}))

(defn learn-languages! [text]
  (let [{:keys [declared associations]} (packed/read text)]
    (catalog/learn-editor-languages! declared (mapv #(update % :regex re-pattern) associations))))

(defn analyze-all
  "Promise of `languages/analyze-file` for each {:path :text}, in order.
  `on-analyzed` runs as each finishes. Rejects when a thread fails."
  [bundle-directory options files on-analyzed]
  (js/Promise.
   (fn [fulfill reject]
     (let [files-in-flight 2
           file-count (count files)
           setup #js {:bundleDirectory bundle-directory
                      :options (packed/write options)
                      :languages (learned-languages-text)}
           threads (vec (repeatedly (max 1 (thread-count file-count))
                                    #(new (.-Worker worker-threads) (path/join bundle-directory "analysis-worker.js")
                                                                  #js {:workerData setup})))
           results (atom (vec (repeat file-count nil)))
           next-index (atom 0)
           remaining (atom file-count)
           settled? (atom false)
           settle! (fn [outcome]
                     (when-not @settled?
                       (reset! settled? true)
                       (run! #(.terminate ^js %) threads)
                       (outcome)))
           send-next! (fn [^js thread]
                        (let [index @next-index]
                          (when (< index file-count)
                            (swap! next-index inc)
                            (let [{file-path :path :keys [text]} (nth files index)]
                              (.postMessage thread #js {:index index :path file-path :text text})))))]
       (doseq [^js thread threads]
         (.on thread "message" (fn [^js reply]
                                 (try
                                   (swap! results assoc (.-index reply) (packed/read (.-facts reply)))
                                   (on-analyzed)
                                   (if (zero? (swap! remaining dec))
                                     (settle! #(fulfill @results))
                                     (send-next! thread))
                                   (catch :default error (settle! #(reject error))))))
         (.on thread "error" (fn [error] (settle! #(reject error))))
         (.on thread "exit" (fn [code] (settle! #(reject (js/Error. (str "An analysis thread stopped with code " code))))))
         (dotimes [_ files-in-flight] (send-next! thread)))))))
