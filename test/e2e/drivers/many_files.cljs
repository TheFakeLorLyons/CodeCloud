(ns many-files
  "The command-line analyzer on a generated folder of many files, outside
  git and as a repository, and the harness drawing what it read."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.many-files :as many-files]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private bundle-name "e2e-many-files")

(defn- run-cli!
  "Runs the command-line analyzer with `arguments`, resolving to {:code
  :seconds :output}."
  [log-name & arguments]
  (let [log-file (path/join (job/work-directory) log-name)]
    (p/let [{:keys [code seconds]} (process/run js/process.execPath
                                                (into [(path/join (job/root) "dist" "cli.js")] arguments)
                                                {:log-file log-file :timeout-seconds 900})]
      {:code code :seconds seconds :output (str (fs/readFileSync log-file "utf8"))})))

(defn- check-summary! [label {:keys [code seconds output]}]
  (let [notice (many-files/notice)
        opening (string/join "\n" (take 20 (string/split-lines output)))]
    (println (str "     " label " took " seconds " s"))
    (check! (str "the analyzer reads " many-files/file-count " files " label) (zero? code) opening)
    (check! (str "it notes the source files past the first " many-files/analyzed-limit " " label)
            (if notice
              (string/includes? output notice)
              (not (string/includes? output "Read the first")))
            opening)))

(defn- draws-the-bundle! [chromium]
  (p/let [page (harness/open! chromium {:data bundle-name :sky "night"})
          ;; A cloud of thousands of pages draws slowly while its layout settles.
          _ (dom/click! page ".totals-toggle" 120000)
          counted (many-files/counted-pages page 60000)
          frame (wait/until #(p/let [found (harness/drawing page)]
                               (when (pos? (first found)) found))
                            60000)
          _ (wait/pause 3000)
          errors (harness/errors page)]
    (check! "the harness counts the pages read by language" (some? counted) (many-files/expected-pages))
    (check! "the harness draws them" (some? frame))
    (check! "the harness raises no page errors" (empty? errors) errors)
    (harness/close! page)))

(check/run!
 (fn []
   (let [directory (many-files/write-project!)
         bundle-file (path/join (job/root) "dev" "data" (str bundle-name ".edn"))]
     (check/on-finish! #(fs/rmSync bundle-file #js {:force true}))
     (p/let [outside-git (run-cli! "summary-outside-git.log" "summary" directory)
             _ (check-summary! "outside git" outside-git)
             _ (fixtures/init! directory)
             in-git (run-cli! "summary-in-git.log" "summary" directory)
             _ (check-summary! "in a repository" in-git)
             {:keys [code]} (run-cli! "bundle.log" "bundle" directory "--history" "1" "--out" bundle-file)
             _ (check! "the analyzer bundles the folder and its commit" (and (zero? code) (fs/existsSync bundle-file)))
             chromium (browser/launch!)]
       (draws-the-bundle! chromium)))))
