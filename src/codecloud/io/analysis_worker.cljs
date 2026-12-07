(ns codecloud.io.analysis-worker
  "The script of each analysis thread. It reads the facts of the files the
  extension's thread posts to it and posts them back as EDN."
  (:require [cljs.reader :as reader]
            [codecloud.io.analysis-workers :as analysis-workers]
            [codecloud.io.task :as task]
            [codecloud.io.tree-sitter :as tree-sitter]
            [codecloud.languages :as languages]))

(defn main [& _arguments]
  (let [^js port (.-parentPort analysis-workers/worker-threads)
        ^js setup (.-workerData analysis-workers/worker-threads)
        options (reader/read-string (.-options setup))]
    (analysis-workers/learn-languages! (.-languages setup))
    (.on port "message"
         (fn [^js file]
           (let [file-path (.-path file)]
             (task/then (tree-sitter/parser-for (.-bundleDirectory setup) [file-path])
                        (fn [{:keys [parse]}]
                          (.postMessage port #js {:index (.-index file)
                                                  :facts (pr-str (languages/analyze-file file-path (.-text file)
                                                                                         (assoc options :parse-tree parse)))}))))))))

(set! *main-cli-fn* main)
