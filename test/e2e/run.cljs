(ns run
  "npm run e2e: CodeCloud's whole test suite. See test/e2e/README.md."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.prepare :as prepare]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.runner :as runner]
            [nbb.core :as nbb]
            [promesa.core :as p]))

(def usage
  "npm run e2e -- [options]

  --only a,b        run only these jobs; a name ending in * matches a prefix
  --skip a,b        leave these jobs out
  --lanes n         jobs at once (default from the machine's cores and memory)
  --shard i/n       run the ith of n equal shares of the jobs, for CI
  --gpu             draw with the GPU when Chromium finds one
  --headed          show the windows
  --scale n         pixels per CSS pixel (default 1)
  --vsix file       test this package instead of packaging the working tree
  --vscode file     run this VS Code instead of the pinned VSCodium
  --vscode-cli f    its command line, when not bin/code beside it
  --no-build        use the builds already in dev/ and dist/
  --update-goldens  write the analyzer's summaries as the new goldens
  --keep            keep each job's folder after it ends
  --list            list the jobs and their expected seconds")

(def ^:private valued-options
  (let [names #(string/split % #",")
        number #(js/parseInt % 10)
        file #(path/resolve %)]
    {"--only" [:only names] "--skip" [:skip names] "--lanes" [:lanes number] "--scale" [:scale identity]
     "--vsix" [:vsix file] "--vscode" [:vscode file] "--vscode-cli" [:vscode-cli file]}))

(def ^:private flags
  {"--gpu" :gpu? "--headed" :headed? "--no-build" :no-build? "--update-goldens" :update-goldens?
   "--keep" :keep? "--list" :list? "--help" :help?})

(defn- parse-arguments [arguments]
  (loop [[argument value & after-value :as remaining] arguments
         options {}]
    (cond
      (nil? argument) options
      (= "--shard" argument) (let [[index shard-count] (map #(js/parseInt % 10) (string/split value #"/"))]
                               (recur after-value (assoc options :shard-index index :shard-count shard-count)))
      (contains? valued-options argument) (let [[option-key parse] (get valued-options argument)]
                                            (recur after-value (assoc options option-key (parse value))))
      (contains? flags argument) (recur (rest remaining) (assoc options (get flags argument) true))
      :else (throw (js/Error. (str "Unknown option " argument "\n\n" usage))))))

(defn- run-directory [root]
  (let [stamp (-> (.toISOString (js/Date.)) (string/replace #"[:T]" "-") (subs 0 19))
        directory (path/join root "out" "e2e" stamp)]
    (fs/mkdirSync directory #js {:recursive true})
    directory))

(defn- prepare!
  "Builds and installs what the selected jobs need, resolving to the
  environment every job receives."
  [{:keys [no-build? vsix vscode vscode-cli gpu? headed? scale update-goldens?]} selected root directory]
  (let [needs (into #{} (mapcat :needs) selected)
        log-file (path/join directory "prepare.log")
        kept-vsix (path/join root "out" "e2e" "codecloud-e2e.vsix")]
    (p/let [_ (when (or (:harness needs) gpu?) (prepare/browsers! log-file root))
            gpu (when gpu? (prepare/gpu))
            _ (when gpu? (println (if gpu
                                    (str "Drawing with " (:renderer gpu))
                                    "No GPU answered Chromium, so the jobs draw in software")))
            _ (when-not no-build?
                (prepare/build! log-file root (cond-> [] (:harness needs) (conj "harness") (:cli needs) (conj "cli"))))
            package (when (:vscode needs)
                      (cond vsix vsix
                            (and no-build? (fs/existsSync kept-vsix)) kept-vsix
                            :else (prepare/package! log-file root (path/dirname kept-vsix))))
            editor (when (:vscode needs)
                     (if vscode
                       {:program vscode
                        :cli (or vscode-cli (path/join (path/dirname vscode) "bin" (if process/windows? "code.cmd" "code")))}
                       (prepare/vscodium! log-file)))
            extensions (when (:vscode needs)
                         (prepare/stand-in-runnable! root)
                         (prepare/install-extension! log-file (:cli editor) package (path/join directory "extensions")))]
      (cond-> {"CODECLOUD_E2E_SCALE" (str (or scale 1))}
        gpu (assoc "CODECLOUD_E2E_GPU" (string/join " " (:switches gpu)))
        headed? (assoc "CODECLOUD_E2E_HEADED" "1")
        update-goldens? (assoc "CODECLOUD_E2E_UPDATE_GOLDENS" "1")
        editor (assoc "CODECLOUD_E2E_VSCODE" (:program editor))
        extensions (assoc "CODECLOUD_E2E_EXTENSIONS" extensions)))))

(defn- main [arguments]
  (let [{:keys [help? lanes keep? headed?] list-jobs? :list? :as options} (parse-arguments arguments)
        root (path/resolve (path/dirname (path/dirname (path/dirname nbb/*file*))))
        selected (runner/select-jobs options)]
    (cond
      help? (do (println usage) (p/resolved 0))
      list-jobs? (do (doseq [{job-name :name :keys [estimate]} selected] (println (str (.padEnd job-name 28) estimate "s")))
                (p/resolved 0))
      (empty? selected) (do (println "No job matches.") (p/resolved 1))
      :else
      (let [directory (run-directory root)]
        (println (str "Preparing " (count selected) " jobs; the log is " (path/join directory "prepare.log")))
        (p/let [environment (prepare! options selected root directory)]
          (runner/run! {:root root :run-directory directory :keep? keep? :environment environment
                        :desktop? (or (not= "linux" js/process.platform) (boolean headed?))
                        :lanes (or lanes (runner/lanes (contains? environment "CODECLOUD_E2E_GPU")))}
                       selected))))))

(-> (main (vec *command-line-args*))
    (p/then #(.exit js/process %))
    (p/catch (fn [error]
               (println (or (.-message error) (str error)))
               (.exit js/process 1))))
