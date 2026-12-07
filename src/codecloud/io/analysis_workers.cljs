(ns codecloud.io.analysis-workers
  "Threads beside the extension's own that analyze files, so a large
  folder's first reading spreads across the processor's cores. Each runs
  the script the analysis-worker build bundles beside the extension."
  (:require ["os" :as os]
            ["path" :as path]
            [cljs.reader :as reader]
            [codecloud.languages.catalog :as catalog]))

(def ^js worker-threads
  ;; Required at run time, since the compiler's list of Node's own modules
  ;; predates this one.
  (js/require "worker_threads"))

(defn- thread-count
  "Threads for `file-count` files: one for each core but the extension's,
  with enough files each to repay starting it."
  [file-count]
  (let [most-threads 8
        fewest-files-each 16
        cores (if (.-availableParallelism os) (.availableParallelism os) (count (.cpus os)))]
    (min most-threads (dec cores) (quot file-count fewest-files-each))))

(defn worthwhile?
  "True when threads read `file-count` files sooner than the extension's
  own thread. That takes two threads at least, since reading their
  replies costs the extension's thread time of its own."
  [file-count]
  (>= (thread-count file-count) 2))

(defn- learned-languages-text
  "The languages learned from VS Code as EDN, each file association's
  regex as its source, for a thread to learn in turn."
  []
  (pr-str {:declared (vec (catalog/editor-languages))
           :associations (mapv #(update % :regex (fn [regex] (.-source regex))) (catalog/file-associations))}))

(defn learn-languages!
  "Learns on a thread the languages `learned-languages-text` gave."
  [text]
  (let [{:keys [declared associations]} (reader/read-string text)]
    (catalog/learn-editor-languages! declared (mapv #(update % :regex re-pattern) associations))))

(defn analyze-all
  "Resolves to what `languages/analyze-file` gives for each of `files`,
  {:path :text}, in order, read by threads running the script in
  `bundle-directory` with the grammars there. Every file takes `options`,
  and `on-analyzed` runs as each finishes. Rejects when a thread fails."
  [bundle-directory options files on-analyzed]
  (js/Promise.
   (fn [fulfill reject]
     (let [files-in-flight 2
           file-count (count files)
           setup #js {:bundleDirectory bundle-directory
                      :options (pr-str options)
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
                                   (swap! results assoc (.-index reply) (reader/read-string (.-facts reply)))
                                   (on-analyzed)
                                   (if (zero? (swap! remaining dec))
                                     (settle! #(fulfill @results))
                                     (send-next! thread))
                                   (catch :default error (settle! #(reject error))))))
         (.on thread "error" (fn [error] (settle! #(reject error))))
         (.on thread "exit" (fn [code] (settle! #(reject (js/Error. (str "An analysis thread stopped with code " code))))))
         (dotimes [_ files-in-flight] (send-next! thread)))))))
