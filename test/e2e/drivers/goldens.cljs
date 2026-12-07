(ns goldens
  "The analyzer's summaries of the fixture projects against test/e2e/goldens."
  (:require ["child_process" :as child-process]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check]
            [codecloud.e2e.golden :as golden]
            [codecloud.e2e.job :as job]))

(def projects
  {"orchard" "test-resources/orchard"
   "polyglot" "test-resources/polyglot"
   "c-family" "test-resources/c-family"
   "demo" "test/e2e/fixtures/demo"})

(defn- summary
  "What the analyzer prints for `project`, without its timing line or the
  line counts, which any edit to a fixture moves."
  [root project]
  (let [outcome (child-process/spawnSync js/process.execPath
                                         #js [(path/join root "dist" "cli.js") "summary" (path/join root project)]
                                         #js {:encoding "utf8" :maxBuffer (* 16 1024 1024)})]
    (->> (string/split-lines (str (.-stdout outcome)))
         (remove #(string/starts-with? % "Analysis took"))
         (map #(-> % (string/replace "\\" "/") (string/replace #"\s+lines \d+$" "")))
         (string/join "\n")
         string/trimr)))

(check/run!
 (fn []
   (let [root (job/root)]
     (doseq [[golden-name project] projects]
       (golden/check-against! (str "the summary of " golden-name)
                              (golden/directory (str golden-name ".txt"))
                              (summary root project))))))
