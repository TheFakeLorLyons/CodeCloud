(ns codecloud.e2e.golden
  "Compares output with files under test/e2e/goldens. --update-goldens
  writes them instead."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :refer [check!]]
            [codecloud.e2e.job :as job]))

(defn directory [& parts]
  (apply path/join (job/root) "test" "e2e" "goldens" parts))

(defn update? []
  (= "1" (job/setting "CODECLOUD_E2E_UPDATE_GOLDENS")))

(defn first-difference
  "One-based."
  [expected actual]
  (let [expected-lines (vec (string/split-lines expected))
        actual-lines (vec (string/split-lines actual))
        index (or (first (keep-indexed (fn [index [wanted found]] (when (not= wanted found) index))
                                       (map vector expected-lines actual-lines)))
                  (min (count expected-lines) (count actual-lines)))]
    {:line (inc index) :expected (get expected-lines index) :actual (get actual-lines index)}))

(defn read-text
  "With Unix line endings and no trailing space, or nil."
  [file]
  (when (fs/existsSync file)
    (string/trimr (string/replace (str (fs/readFileSync file "utf8")) "\r\n" "\n"))))

(defn check-against! [label file actual]
  (let [actual (string/trimr actual)]
    (if (update?)
      (do (fs/mkdirSync (path/dirname file) #js {:recursive true})
          (fs/writeFileSync file (str actual "\n"))
          (check! (str "wrote the golden of " label) true))
      (let [expected (read-text file)]
        (check! (str label " matches its golden")
                (= expected actual)
                (if expected
                  (first-difference expected actual)
                  "no golden is kept; run the job with --update-goldens"))))))
