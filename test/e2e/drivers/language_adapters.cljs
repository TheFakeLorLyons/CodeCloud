(ns language-adapters
  "The examples under test/example/language-adapters. Those that run print
  the goldens, the page plays the same escapes, the style sheets compile
  alike, and the analyzer reads each as its golden digest says."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["path" :as path]
            [cljs.reader :as reader]
            [clojure.pprint :as pprint]
            [clojure.set :as set]
            [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.golden :as golden]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.static-server :as static-server]
            [promesa.core :as p]))

(def ^:private languages ["c" "clojure" "cpp" "css" "html" "java" "javascript" "python" "r" "rust" "shell" "typescript"])

(def ^:private runs
  "Each named for its golden under goldens/noclip. The last reads its moves
  from standard input."
  [{:golden "noclip-seed-7" :arguments ["noclip" "--seed" "7"]}
   {:golden "noclip-seed-2026-level-1" :arguments ["noclip" "--seed" "2026" "--width" "12" "--height" "6" "--level" "1"]}
   {:golden "noclip-seed-31337-level-2" :arguments ["noclip" "--seed" "31337" "--width" "5" "--height" "4" "--level" "2"]}
   {:golden "noclip-largest-seed" :arguments ["noclip" "--seed" "4294967295" "--width" "3" "--height" "2"]}
   {:golden "noclip-zero-state" :arguments ["noclip" "--seed" "2654435769" "--width" "4" "--height" "3"]}
   {:golden "escape-noclips-out" :arguments ["escape" "--seed" "43" "--moves" "wx dsasdsddwawwddddds"]}
   {:golden "escape-caught" :arguments ["escape" "--seed" "7" "--moves" "ssdddwdsssdwddwwwaaaaas"]}
   {:golden "escape-lost" :arguments ["escape" "--seed" "31337" "--width" "5" "--height" "4" "--level" "2" "--moves" "xxxxxxxxx"]}
   {:golden "escape-wandering" :arguments ["escape" "--seed" "2026" "--width" "12" "--height" "6" "--level" "1" "--moves" "ddss"]}
   {:golden "escape-noclips-out" :arguments ["escape" "--seed" "43"] :input "wx dsasdsddwawwddddds\n"}])

(def ^:private refused
  "Every example exits with status 2 on these, and only writes to standard error."
  [["noclip" "--width" "0"] ["noclip" "--height" "1001"] ["noclip" "--level" "3"] ["noclip" "--seed" "-1"]
   ["noclip" "--seed" "4294967296"] ["noclip" "--seed" "7x"] ["noclip" "--seed"] ["noclip" "--bogus" "1"]
   ["noclip" "--moves" "d"] ["escape" "--moves"]])

(def ^:private node js/process.execPath)

(defn- example-folder [language]
  (path/join (job/root) "test" "example" "language-adapters" language))

(defn- expected-run [golden-name]
  (golden/read-text (golden/directory "noclip" (str golden-name ".txt"))))


;; Programs

(defn- run-program
  "{:status :output :errors}."
  [program arguments {:keys [folder input env]}]
  (let [outcome (child-process/spawnSync program (clj->js arguments)
                                         #js {:cwd folder
                                              :input (or input "")
                                              :encoding "utf8"
                                              :env (js/Object.assign #js {} js/process.env (clj->js env))
                                              :timeout (* 5 60 1000)
                                              :maxBuffer (* 16 1024 1024)})]
    {:status (.-status outcome)
     :output (string/replace (str (.-stdout outcome)) "\r\n" "\n")
     :errors (str (.-stderr outcome) (some-> (.-error outcome) .-message))}))

(defn- version-of
  "[major minor], or nil when it doesn't run."
  [program]
  (let [{:keys [status output errors]} (run-program program ["--version"] {})]
    (when (= 0 status)
      (some->> (re-find #"(\d+)\.(\d+)" (str output errors)) rest (mapv js/parseInt)))))

(defn- status-text
  "Windows writes large ones as 0xC0000135, for a missing DLL."
  [status]
  (if (and (number? status) (> status 255))
    (str "0x" (string/upper-case (.toString status 16)))
    (str status)))

(defn- at-least? [version wanted]
  (boolean (and version (not (neg? (compare version wanted))))))

(defn- sources-in [folder extension]
  (sort (filter #(string/ends-with? % extension) (fs/readdirSync folder))))

(defn- built? [label compiler arguments folder]
  (let [{:keys [status errors]} (run-program compiler arguments {:folder folder})]
    (check! (str "the " label " example builds") (= 0 status) (string/join "\n" (take 12 (string/split-lines errors))))))

(def ^:private cpp-runtime-flags
  "On Windows an older libstdc++-6.dll on the PATH would stop the program,
  so it carries its own runtime."
  (if (= "win32" js/process.platform) ["-static"] []))

(defn- cpp-shortfall
  "Why the C++ example can't run here, or nil. It needs C++20's std::format."
  []
  (let [folder (path/join (job/work-directory) "format-probe")]
    (fs/mkdirSync folder #js {:recursive true})
    (fs/writeFileSync (path/join folder "probe.cpp")
                      "#include <format>\nint main() { return std::format(\"{}\", 0) == \"0\" ? 0 : 1; }\n")
    (let [built (run-program "c++" (concat ["-std=c++20"] cpp-runtime-flags ["-o" "probe" "probe.cpp"]) {:folder folder})]
      (if (not= 0 (:status built))
        (str "its C++ compiler did not build a probe using C++20's std::format: "
             (first (string/split-lines (string/trim (:errors built)))))
        (let [{:keys [status]} (run-program (path/join folder "probe") [] {:folder folder})]
          (when (not= 0 status)
            (str "the programs its C++ compiler builds end with status " (status-text status) " here")))))))

(defn- prepare-c [folder]
  (if-not (version-of "cc")
    {:skip "it needs a C compiler, cc"}
    (let [library (remove #{"noclip.c" "escape.c"} (sources-in (path/join folder "src") ".c"))
          build (fn [command]
                  (built? (str "C " command) "cc"
                          (concat ["-std=c11" "-O2" "-Iinclude" "-o" (path/join "build" command) (str "src/" command ".c")]
                                  (map #(str "src/" %) library))
                          folder))]
      (fs/mkdirSync (path/join folder "build") #js {:recursive true})
      (if (every? build ["noclip" "escape"])
        {:invoke (fn [command arguments] [(path/join folder "build" command) arguments])}
        {:skip "it did not build"}))))

(defn- prepare-cpp [folder]
  (if-not (version-of "c++")
    {:skip "it needs a C++ compiler, c++"}
    (if-let [shortfall (cpp-shortfall)]
      {:skip shortfall}
      (if (built? "C++" "c++"
                  (concat ["-std=c++20" "-O2"] cpp-runtime-flags ["-Iinclude" "-o" "backrooms" "main.cpp"]
                          (map #(str "src/" %) (sources-in (path/join folder "src") ".cpp")))
                  folder)
        {:invoke (fn [command arguments] [(path/join folder "backrooms") (cons command arguments)])}
        {:skip "it did not build"}))))

(defn- prepare-rust [folder]
  (cond
    (not (at-least? (version-of "cargo") [1 66])) {:skip "it needs Rust 1.66 or later, with cargo"}
    (built? "Rust" "cargo" ["build" "--release" "--offline" "--locked" "--target-dir" "build"] folder)
    {:invoke (fn [command arguments] [(path/join folder "build" "release" command) arguments])}
    :else {:skip "it did not build"}))

(def ^:private java-compiler
  "A Java without its own javac command may still hold the compiler."
  ["-m" "jdk.compiler/com.sun.tools.javac.Main"])

(defn- prepare-java [folder]
  (let [sources (->> (fs/readdirSync (path/join folder "src") #js {:recursive true})
                     (filter #(string/ends-with? % ".java"))
                     sort
                     (map #(path/join "src" %)))
        printed (fn [arguments]
                  (let [{:keys [status output]} (run-program "java" arguments {})]
                    (when (= 0 status) output)))
        ;; A first release writes no minor version, as in openjdk 22.
        major-version (js/parseInt (re-find #"\d+" (or (printed ["--version"]) "0")))]
    (cond
      (< major-version 21) {:skip "it needs Java 21 or later"}
      (nil? (printed (concat java-compiler ["--version"]))) {:skip "its Java has no compiler, which a JDK holds"}
      (built? "Java" "java" (concat java-compiler ["-Xlint:all" "-Werror" "-d" "build"] sources) folder)
      {:invoke (fn [command arguments] ["java" (concat ["-cp" "build" (str "backrooms.cli." (string/capitalize command))] arguments)])}
      :else {:skip "it did not build"})))

(def ^:private runnable
  "Each readies a copy, giving {:invoke :env} or {:skip reason}. :invoke
  takes a command and its arguments, and gives [program arguments]."
  [{:label "Python" :language "python"
    :prepare (fn [_folder]
               (if-let [python (first (filter #(at-least? (version-of %) [3 12]) ["python3" "python"]))]
                 {:env {"PYTHONDONTWRITEBYTECODE" "1"}
                  :invoke (fn [command arguments] [python (cons (str command ".py") arguments)])}
                 {:skip "it needs Python 3.12 or later"}))}
   {:label "JavaScript" :language "javascript"
    :prepare (fn [_folder]
               {:invoke (fn [command arguments] [node (cons (str "bin/" command ".mjs") arguments)])})}
   {:label "TypeScript" :language "typescript"
    :prepare (fn [_folder]
               (if (at-least? (mapv js/parseInt (take 2 (string/split js/process.versions.node #"\."))) [22 7])
                 {:invoke (fn [command arguments]
                            [node (concat ["--experimental-transform-types" "--no-warnings" (str "src/cli/" command ".ts")]
                                          arguments)])}
                 {:skip "it needs Node 22.7 or later"}))}
   {:label "Clojure on nbb" :language "clojure"
    :prepare (fn [_folder]
               (let [nbb (path/join (job/root) "node_modules" "nbb" "cli.js")]
                 {:invoke (fn [command arguments]
                            [node (concat [nbb "-cp" "src" "-m" (str "backrooms." command)] arguments)])}))}
   {:label "Clojure on the JVM" :language "clojure"
    :prepare (fn [_folder]
               (if (version-of "clojure")
                 {:invoke (fn [command arguments] ["clojure" (cons (str "-M:" command) arguments)])}
                 {:skip "it needs the Clojure CLI"}))}
   {:label "shell" :language "shell"
    :prepare (fn [_folder]
               (if (at-least? (version-of "bash") [4 3])
                 {:invoke (fn [command arguments]
                            ["bash" (cons (if (= "noclip" command) "bin/noclip" "bin/escape.sh") arguments)])}
                 {:skip "it needs Bash 4.3 or later"}))}
   {:label "R" :language "r"
    :prepare (fn [_folder]
               (if (at-least? (version-of "Rscript") [4 1])
                 {:invoke (fn [command arguments] ["Rscript" (cons (str "bin/" command ".R") arguments)])}
                 {:skip "it needs R 4.1 or later"}))}
   {:label "Rust" :language "rust" :prepare prepare-rust}
   {:label "Java" :language "java" :prepare prepare-java}
   {:label "C" :language "c" :prepare prepare-c}
   {:label "C++" :language "cpp" :prepare prepare-cpp}])

(defn- copy-example!
  "Builds stay out of the repository."
  [language]
  (let [copy (path/join (job/work-directory) language)]
    (fs/rmSync copy #js {:recursive true :force true})
    (fs/cpSync (example-folder language) copy #js {:recursive true})
    copy))


;; The runnable examples

(defn- check-runs! [{:keys [label folder invoke env]}]
  (doseq [{golden-name :golden :keys [arguments input]} runs
          :let [[program program-arguments] (invoke (first arguments) (rest arguments))
                {:keys [status output errors]} (run-program program program-arguments
                                                            {:folder folder :input input :env env})
                expected (expected-run golden-name)
                actual (string/trimr output)]]
    (check! (str label ": " (first arguments) " prints " golden-name (when input " from standard input"))
            (and (= 0 status) (= expected actual))
            (if (= 0 status)
              (golden/first-difference (or expected "") actual)
              {:status (status-text status) :errors (string/trim errors)}))))

(defn- check-contract! [{:keys [label folder invoke env]}]
  (let [outcome (fn [[command & arguments]]
                  (let [[program program-arguments] (invoke command arguments)]
                    (run-program program program-arguments {:folder folder :env env})))]
    (doseq [arguments refused
            :let [{:keys [status output errors]} (outcome arguments)]]
      (check! (str label ": " (first arguments) " refuses " (string/join " " (rest arguments)))
              (and (= 2 status) (string/blank? output) (not (string/blank? errors)))
              {:status (status-text status) :output (subs output 0 (min 200 (count output))) :errors (string/trim errors)}))
    (doseq [command ["noclip" "escape"]
            :let [{:keys [status output]} (outcome [command "--help"])]]
      (check! (str label ": " command " explains itself under --help")
              (and (= 0 status) (string/includes? output "almond water"))
              {:status (status-text status)}))))

(defn- check-runnable-examples! []
  (doseq [{:keys [label language prepare]} runnable
          :let [folder (copy-example! language)
                {:keys [skip] :as prepared} (prepare folder)]]
    (if skip
      (println (str "skip " label ", since " skip))
      (let [example (assoc prepared :label label :folder folder)]
        (check-runs! example)
        (check-contract! example)))))


;; The style sheets

(defn- declarations
  "#{[context property value]}, without comments or space."
  [css]
  (let [text (-> css (string/replace #"(?s)/\*.*?\*/" "") (string/replace #"\s+" ""))]
    (loop [characters (seq text)
           pending ""
           context []
           found #{}]
      (if-let [character (first characters)]
        (let [declared (fn [] (if-let [[_ property value] (re-matches #"([^:]+):(.+)" pending)]
                                (conj found [context property value])
                                found))]
          (case character
            "{" (recur (rest characters) "" (conj context pending) found)
            ";" (recur (rest characters) "" context (declared))
            "}" (recur (rest characters) "" (pop context) (declared))
            (recur (rest characters) (str pending character) context found)))
        found))))

(defn- check-style-sheets!
  "Only with the compilers on the path."
  []
  (let [folder (example-folder "css")
        compiled (fn [compiler arguments]
                   (let [{:keys [status output errors]} (run-program compiler arguments {:folder folder})]
                     (when (check! (str compiler " compiles " (last arguments)) (= 0 status) (string/trim errors))
                       (declarations output))))]
    (if-not (and (version-of "sass") (version-of "lessc"))
      (println "skip the style sheets' compilers, since they need sass and lessc on the path")
      (let [[scss sass less] [(compiled "sass" ["--no-source-map" "scss/main.scss"])
                              (compiled "sass" ["--no-source-map" "sass/main.sass"])
                              (compiled "lessc" ["less/main.less"])]]
        (doseq [[flavor flavor-rules] [["Sass" sass] ["Less" less]]
                :when (and scss flavor-rules)]
          (check! (str "the " flavor " sheets declare what the SCSS sheets declare")
                  (= scss flavor-rules)
                  {:only-in-scss (take 3 (set/difference scss flavor-rules))
                   :only-in-the-other (take 3 (set/difference flavor-rules scss))}))))))


;; The analyzer

(defn- digest
  "Each page's language, files, description, definitions with their uses,
  and requires."
  [bundle-text]
  (into (sorted-map)
        (for [[page-id {:keys [language doc definitions requires external-requires parse-error? files]}]
              (get-in (reader/read-string bundle-text) [:snapshot :namespaces])]
          [page-id {:language language
                    :files (mapv :path files)
                    :parse-error? (boolean parse-error?)
                    :doc (some-> doc string/split-lines first)
                    :definitions (mapv (juxt :name :kind :inbound-count) definitions)
                    :requires (vec (sort requires))
                    :external (vec (sort external-requires))}])))

(defn- check-digest! [language]
  (let [bundle-file (path/join (job/work-directory) (str language "-bundle.edn"))
        {:keys [status errors]} (run-program node [(path/join (job/root) "dist" "cli.js") "bundle"
                                                   (example-folder language) "--out" bundle-file]
                                             {})]
    (when (check! (str "the analyzer reads the " language " example") (= 0 status) (string/trim errors))
      (let [pages (digest (fs/readFileSync bundle-file "utf8"))]
        (check! (str "every page of the " language " example parses")
                (not-any? :parse-error? (vals pages))
                (vec (keep (fn [[page-id {:keys [parse-error?]}]] (when parse-error? page-id)) pages)))
        (golden/check-against! (str "the digest of the " language " example")
                               (golden/directory "language-adapters" (str language ".edn"))
                               (-> (with-out-str (pprint/pprint pages))
                                   (string/replace "\\\\" "/")
                                   (string/replace #"[ \t]+\n" "\n")))))))


;; The page

(defn- page-lines
  "What the page shows, as the lines a command-line example prints."
  [page base-address [command & arguments]]
  (let [options (apply array-map arguments)
        query (string/join "&" (for [[flag value] (dissoc options "--moves")] (str (subs flag 2) "=" value)))
        part-text (fn [part] (.textContent (.locator page (str "backrooms-level [data-part=\"" part "\"]"))))]
    (p/let [_ (.goto page (str base-address "/index.html?" query))
            banner (part-text "banner")
            first-map (part-text "map")]
      (if (= "noclip" command)
        (p/let [summary (part-text "summary")]
          [banner first-map summary])
        (p/let [_ (.type (.-keyboard page) (get options "--moves"))
                ended (.count (.locator page "backrooms-level dialog[open]"))
                _ (when (zero? ended) (.click page "backrooms-level [data-part=\"stop\"]"))
                turns (.allTextContents (.locator page "backrooms-level [data-part=\"log\"] li"))
                last-map (part-text "map")]
          (concat [banner first-map] turns [last-map]))))))

(defn- check-page!
  "In Chromium, from 127.0.0.1."
  []
  (p/let [{:keys [server port]} (static-server/start! (example-folder "html"))
          _ (check/on-finish! #(.close server))
          chromium (browser/launch!)
          page (.newPage chromium)
          page-errors (atom [])
          _ (.on page "pageerror" #(swap! page-errors conj (.-message %)))
          _ (browser/screenshot-on-failure! page "language-adapters")
          base-address (str "http://127.0.0.1:" port)
          _ (p/loop [pending (remove :input runs)]
              (when-let [{golden-name :golden :keys [arguments]} (first pending)]
                (p/let [lines (page-lines page base-address arguments)]
                  (let [actual (string/trimr (string/join "\n" lines))
                        expected (expected-run golden-name)]
                    (check! (str "the page shows " golden-name)
                            (= expected actual)
                            (golden/first-difference (or expected "") actual)))
                  (p/recur (rest pending)))))
          _ (.goto page (str base-address "/index.html?width=0"))
          refusal (.textContent (.locator page "backrooms-level [data-part=\"summary\"]"))]
    (check! "the page refuses a width of 0" (string/includes? refusal "width takes a whole number") refusal)
    (check! "the page runs without errors" (empty? @page-errors) @page-errors)))


(check/run!
 (fn []
   (check-runnable-examples!)
   (check-style-sheets!)
   (run! check-digest! languages)
   (check-page!)))
