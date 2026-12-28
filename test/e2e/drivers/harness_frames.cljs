(ns harness-frames
  "What frames cost on a cloud of 600 pages, in files highlighted and draw
  calls, since times would fail on a busy machine. The host gives the
  minimaps of the Clojure pages, and the view works out the Kotlin ones."
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private bundle-name "e2e-frames")

(def ^:private page-count 600)

(def ^:private clojure-page-count 200)

(defn- clojure-text [index]
  (string/join "\n" (into [(str "(ns area.unit-" index ")") ""]
                          (map (fn [number] (str "(def value-" number " " number ")")))
                          (range 8))))

(defn- kotlin-text [index]
  (str "class Unit" index " {\n"
       (string/join (map (fn [number] (str "  val value" number " = " number "\n")) (range 8)))
       "}\n"))

(defn- write-project! []
  (let [directory (fs/mkdtempSync (path/join (os/tmpdir) "codecloud-frames-"))]
    (check/on-finish! #(process/delete! directory))
    (dotimes [index page-count]
      (if (< index clojure-page-count)
        (fixtures/write! directory (str "src/area/unit_" index ".clj") (clojure-text index))
        (fixtures/write! directory (str "src/area/Unit" index ".kt") (kotlin-text index))))
    directory))

(defn- bundle! [directory]
  (let [bundle-file (path/join (job/root) "dev" "data" (str bundle-name ".edn"))]
    (check/on-finish! #(fs/rmSync bundle-file #js {:force true}))
    (p/let [{:keys [code]} (process/run js/process.execPath
                                        [(path/join (job/root) "dist" "cli.js") "bundle" directory "--out" bundle-file]
                                        {:log-file (path/join (job/work-directory) "bundle.log") :timeout-seconds 120})]
      code)))

(defn- turn-cloud!
  "So frames keep coming."
  [page]
  (let [^js mouse (.-mouse page)]
    (p/do (.move mouse 640 40)
          (.down mouse)
          (p/loop [step 0]
            (when (< step 40)
              (p/do (.move mouse (+ 640 (* 150 (js/Math.sin (/ step 6)))) 40)
                    (wait/pause 50)
                    (p/recur (inc step)))))
          (.up mouse))))

(defn- check-highlighted-once! [label [sources times]]
  (check! (str label ", each file was highlighted once") (= sources times) {:files sources :times times}))

(defn- minimap-counts
  "[clojure kotlin]."
  [page]
  (p/let [page-ids (harness/minimaps page)]
    (let [kotlin-count (count (filter #(string/ends-with? % ".kt") page-ids))]
      [(- (count page-ids) kotlin-count) kotlin-count])))

(defn- filling-in [page]
  ;; Well past the 48 files whose highlighted lines the pages cache.
  (let [enough-kotlin 100
        enough-clojure 60]
    (p/let [_ (turn-cloud! page)
            filled (wait/until #(p/let [[clojure-count kotlin-count] (minimap-counts page)]
                                  (and (<= enough-clojure clojure-count) (<= enough-kotlin kotlin-count)))
                               120000)]
      (check! (str "the pages of a turning cloud fill in, " (+ enough-kotlin enough-clojure) " of them and more") (some? filled))
      (p/let [[sources :as counts] (harness/highlighted page)
              [clojure-count kotlin-count] (minimap-counts page)]
        (check-highlighted-once! "while they filled in" counts)
        (check! "and none whose minimap the host worked out" (<= sources kotlin-count)
                {:highlighted sources :kotlin kotlin-count :clojure clojure-count})))))

(defn- check-drawn-together!
  "Pages too small to read take few draw calls."
  [page]
  (let [most-calls 40]
    (p/let [[draw-calls] (harness/drawing page)
            page-ids (harness/minimaps page)]
      (check! (str "at most " most-calls " calls draw them") (<= draw-calls most-calls)
              {:calls draw-calls :pages (count page-ids)}))))

(defn- reading [page]
  (let [^js mouse (.-mouse page)]
    (p/let [_ (.move mouse 640 400)
            _ (p/loop [step 0]
                (when (< step 12)
                  (p/do (.wheel mouse 0 -240)
                        (wait/pause 100)
                        (p/recur (inc step)))))
            _ (harness/still! page)
            _ (wait/pause 3000)
            counts (harness/highlighted page)]
      (check-highlighted-once! "with the camera close enough to read" counts))))

(check/run!
 (fn []
   (p/let [code (bundle! (write-project!))
           _ (check! (str "the analyzer bundles a folder of " page-count " files") (zero? code))
           chromium (browser/launch!)
           page (harness/open! chromium {:data bundle-name :sky "simple"})
           _ (filling-in page)
           _ (check-drawn-together! page)
           _ (reading page)
           errors (harness/errors page)]
     (check! "the cloud raises no page errors" (empty? errors) errors))))
