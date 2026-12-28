(ns codecloud.io.analyzer
  "Analyzes a cloud's folder, as it is on disk or at a commit. Facts are
  cached by path and content."
  (:require [codecloud.io.analysis-workers :as analysis-workers]
            [codecloud.io.files :as files]
            [codecloud.io.git :as git]
            [codecloud.io.task :as task]
            [codecloud.io.tree-sitter :as tree-sitter]
            [codecloud.languages :as languages]
            [codecloud.model.config :as config]
            [codecloud.model.ignore :as ignore]
            [codecloud.model.ignored :as ignored]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.selection :as selection]
            [codecloud.model.snapshot :as snapshot]
            [codecloud.model.snapshot-difference :as snapshot-difference]
            [codecloud.model.source :as source]))

(def ^:private working-tree
  "Snapshot id of the files on disk."
  :working-tree)

(def ^:private file-limit
  "Most files one snapshot analyzes."
  6000)

(def ^:private nothing-known
  "What an analyzer keeps between readings. :working-facts and
  :history-facts are {facts-key facts}, :stamps {path {:stamp :content-key
  :settled?}}, and :repository-root joins them once git has said."
  {:working-facts {}
   :history-facts {:recent {} :older {}}
   :stamps {}
   :working-build nil
   :snapshots {:order [] :by-id {}}})

(defn create-analyzer
  "`bundle-directory` holds the grammars and the worker script. Without it,
  C and C++ are read by their tokens and nothing is threaded."
  [{:keys [root-directory git-executable bundle-directory]}]
  {:root-directory root-directory
   :git-executable (or git-executable "git")
   :bundle-directory bundle-directory
   :known (atom nothing-known)})

(defn repository-root [{:keys [git-executable root-directory known]}]
  (if (contains? @known :repository-root)
    (task/resolved (:repository-root @known))
    (task/then (git/repository-root git-executable root-directory)
               (fn [found-root]
                 (swap! known assoc :repository-root found-root)
                 found-root))))

(defn read-configuration
  "Promise of {:config :problems}. Defaults, then deps.edn's
  :codecloud/config, then the cloud file."
  [analyzer cloud-file-text]
  (task/then (files/read-text (files/absolute-path (:root-directory analyzer) "deps.edn"))
             (fn [deps-text]
               (let [from-deps (if deps-text
                                 (config/deps-edn-config deps-text)
                                 {:config {} :problems []})
                     from-cloud-file (config/cloud-file-config (or cloud-file-text ""))]
                 {:config (config/combine (:config from-deps) (:config from-cloud-file))
                  :problems (into (:problems from-deps) (:problems from-cloud-file))}))))

(defn- configured-rule-sets [configuration]
  [(ignore/rule-set "" (concat config/always-ignored (:ignore configuration)))])

(defn- own-path-predicate [configuration]
  (let [scope (selection/compile-selection {:include (:include configuration)
                                            :ignore (concat config/always-ignored (:ignore configuration))})
        source-path? (config/source-path-predicate configuration)]
    (fn [path]
      (and (source-path? path)
           (selection/selected? scope path)))))

(defn- shown-paths [configuration]
  (ignored/chosen-paths (:shown-ignored configuration)))

(defn wanted-path-predicate
  "Git's own ignore rules apply separately."
  [configuration]
  (let [own? (own-path-predicate configuration)
        shown? (ignored/shown-predicate (shown-paths configuration))]
    (fn [path]
      (or (own? path) (shown? path)))))

(defn- measuring-options [configuration]
  (select-keys configuration [:flags :complection]))

(defn- facts-key [path content-key measuring]
  [path content-key measuring])

(defn- parser-notice [error]
  (when error
    (str "C and C++ pages show includes without definitions, since their grammars did not load: " error)))

(defn- cached-facts
  "::skipped for a file read before and left out, nil for one never read."
  [{:keys [known]} cache-key]
  (let [{:keys [working-facts history-facts]} @known]
    (or (get working-facts cache-key)
        (get-in history-facts [:recent cache-key])
        (get-in history-facts [:older cache-key]))))

(defn- remember-history-facts!
  "Two generations. When the newer fills it becomes the older, and the
  older is dropped."
  [{:keys [known]} cache-key facts]
  (let [generation-limit 20000]
    (swap! known update :history-facts
           (fn [{:keys [recent older]}]
             (if (< (count recent) generation-limit)
               {:recent (assoc recent cache-key facts) :older older}
               {:recent {cache-key facts} :older recent})))))

(defn- unless-skipped [facts]
  (when-not (= ::skipped facts) facts))

(defn- marked [facts content-key]
  (if facts (assoc facts :content-key content-key) ::skipped))

(defn- analyzed-here [path content-key text measuring parse]
  (marked (languages/analyze-file path text (assoc measuring :parse-tree parse)) content-key))

(defn- facts-for [analyzer path content-key text measuring parse remember!]
  (let [cache-key (facts-key path content-key measuring)
        found (or (cached-facts analyzer cache-key)
                  (when text (analyzed-here path content-key text measuring parse)))]
    (when found
      (remember! cache-key found)
      (unless-skipped found))))

(defn- analyzed-facts
  "Many files go to threads. Few, or all when a thread fails, are read here
  with pauses for the event loop."
  [{:keys [bundle-directory]} readings measuring parse on-progress]
  (let [progress-interval 40
        files-per-turn 16
        total (count readings)
        done-count (atom 0)
        on-analyzed (fn []
                      (let [finished (swap! done-count inc)]
                        (when (and on-progress (zero? (mod finished progress-interval)))
                          (on-progress {:done finished :total total}))))
        read-here (fn []
                    (-> (task/map-limited 1
                                          (fn [few-readings]
                                            (task/then (task/next-turn)
                                                       (fn [_]
                                                         (mapv (fn [{:keys [path content-key text]}]
                                                                 (on-analyzed)
                                                                 (analyzed-here path content-key text measuring parse))
                                                               few-readings))))
                                          (partition-all files-per-turn readings))
                        (task/then #(into [] cat %))))]
    (if (and bundle-directory (analysis-workers/worthwhile? total))
      (-> (analysis-workers/analyze-all bundle-directory measuring (mapv #(select-keys % [:path :text]) readings) on-analyzed)
          (task/then #(mapv marked % (map :content-key readings)))
          (task/recover (fn [_error]
                          (reset! done-count 0)
                          (read-here))))
      (read-here))))

(defn- facts-of-readings
  "A reading is {:path :content-key} with :text, or with :facts when the
  file's stamp shows them known. nil for a file that could not be read."
  [analyzer readings measuring parse remember! on-progress]
  (let [known (mapv (fn [{:keys [path content-key facts] :as reading}]
                      (cond-> reading
                        (and reading (nil? facts)) (assoc :facts (cached-facts analyzer (facts-key path content-key measuring)))))
                    readings)
        unknown (filterv #(and (:text %) (nil? (:facts %))) known)]
    (task/then (analyzed-facts analyzer unknown measuring parse on-progress)
               (fn [analyzed-list]
                 (let [fresh (zipmap (map :path unknown) analyzed-list)]
                   (mapv (fn [{:keys [path content-key facts]}]
                           (when-let [found (or facts (get fresh path))]
                             (remember! (facts-key path content-key measuring) found)
                             (unless-skipped found)))
                         known))))))

(defn- wanted-facts [configuration facts-list]
  (filterv #(and % (or (:manifest %) (:ignored? %) (config/language-wanted? configuration (:language %)))) facts-list))

(defn- marked-ignored [facts-list shown]
  (let [shown? (set shown)]
    (mapv #(if (and % (shown? (:path %))) (assoc % :ignored? true) %) facts-list)))

(defn- remember-snapshot!
  "Commits kept share the pages they have in common."
  [{:keys [known]} built-snapshot]
  (let [snapshot-limit 80
        {previous-ids :order kept :by-id} (:snapshots @known)
        snapshot-value (snapshot-difference/sharing (get kept (peek previous-ids)) built-snapshot)]
    (swap! known update :snapshots
           (fn [{:keys [order by-id]}]
             (let [order (conj (vec (remove #(= % (:id snapshot-value)) order)) (:id snapshot-value))
                   evicted (drop-last snapshot-limit order)]
               {:order (vec (take-last snapshot-limit order))
                :by-id (apply dissoc (assoc by-id (:id snapshot-value) snapshot-value) evicted)})))
    snapshot-value))

(defn forget-snapshots!
  "For when the configuration changes."
  [{:keys [known]}]
  (swap! known merge (select-keys nothing-known [:snapshots :working-build :stamps])))

(defn remembered-snapshot [{:keys [known]} sha]
  (get-in @known [:snapshots :by-id sha]))

(defn- limit-notice [skipped-count]
  (when (pos? skipped-count)
    (str "Read the first " file-limit " source files and skipped " skipped-count
         " more. Folders under :ignore in the cloud file focus it.")))

(defn- shown-files [{:keys [root-directory]} configuration]
  (task/then (task/all (for [chosen (shown-paths configuration)]
                         (if (ignored/folder-path? chosen)
                           (files/files-under root-directory (subs chosen 0 (dec (count chosen))))
                           (task/then (files/stamp (files/absolute-path root-directory chosen))
                                      (fn [stamp] (if stamp [chosen] []))))))
             (fn [found] (vec (distinct (apply concat found))))))

(defn- working-tree-paths [analyzer configuration]
  (let [{:keys [git-executable root-directory]} analyzer
        own? (own-path-predicate configuration)]
    (task/then (task/all [(task/then (repository-root analyzer)
                                     (fn [repository-root-path]
                                       (if repository-root-path
                                         (task/then (git/working-tree-files git-executable root-directory)
                                                    (fn [paths] (filterv own? paths)))
                                         (files/walk-files root-directory (configured-rule-sets configuration) own?))))
                          (shown-files analyzer configuration)])
               (fn [[own shown]]
                 (let [own-set (set own)]
                   {:own own :shown (filterv #(not (contains? own-set %)) shown)})))))

(defn- working-text [analyzer open-text path]
  (if-let [text (open-text path)]
    (task/resolved text)
    (files/read-text (files/absolute-path (:root-directory analyzer) path))))

(defn- working-file-reading
  "An unchanged stamp saves the read, unless the last read was within
  seconds of a change, which a coarse clock could hide."
  [analyzer path measuring open-text]
  (if-let [text (open-text path)]
    (task/resolved {:path path :content-key (files/content-key text) :text text})
    (let [file-path (files/absolute-path (:root-directory analyzer) path)
          stamped-at (js/Date.now)
          settle-milliseconds 3000]
      (task/then
       (files/stamp file-path)
       (fn [stamp]
         (let [last-read (get-in @(:known analyzer) [:stamps path])
               known-facts (when (and stamp (:settled? last-read) (= stamp (:stamp last-read)))
                             (cached-facts analyzer (facts-key path (:content-key last-read) measuring)))]
           (cond
             (nil? stamp) nil
             known-facts {:path path :content-key (:content-key last-read) :facts known-facts}
             :else (task/then (files/read-text file-path)
                              (fn [text]
                                (when text
                                  (let [content-key (files/content-key text)]
                                    (swap! (:known analyzer) assoc-in [:stamps path]
                                           {:stamp stamp
                                            :content-key content-key
                                            :settled? (> (- stamped-at (first stamp)) settle-milliseconds)})
                                    {:path path :content-key content-key :text text})))))))))))

(defn- working-tree-facts [analyzer configuration paths on-progress open-text parse]
  (let [parallel-reads 16
        measuring (measuring-options configuration)
        used (atom {})
        remember! (fn [cache-key facts] (swap! used assoc cache-key facts))]
    (-> (task/map-limited parallel-reads #(working-file-reading analyzer % measuring open-text) paths)
        (task/then #(facts-of-readings analyzer % measuring parse remember! on-progress))
        (task/then (fn [facts-list]
                     (swap! (:known analyzer) #(-> %
                                                   (assoc :working-facts @used)
                                                   (update :stamps select-keys paths)))
                     facts-list)))))

(defn- compared-with-commit
  "Promise of {path {:changes :changed-lines :base-key :base-text}} for the
  files whose lines differ."
  [{:keys [git-executable root-directory] :as analyzer} committed open-text]
  (let [parallel-reads 16]
    (task/then
     (git/read-blobs git-executable root-directory (distinct (keep val committed)))
     (fn [texts-by-blob]
       (task/then
        (task/map-limited
         parallel-reads
         (fn [[path blob]]
           (task/then
            (working-text analyzer open-text path)
            (fn [text]
              (when text
                (let [base-text (source/normalize-text (get texts-by-blob blob ""))
                      change-counts (line-changes/change-counts
                                     (source/split-lines base-text)
                                     (source/split-lines (source/normalize-text text)))]
                  (when (pos? (:changes change-counts))
                    [path (assoc change-counts
                                 :base-key (or blob "new")
                                 :base-text base-text)]))))))
         committed)
        (fn [entries] (into {} (filter some?) entries)))))))

(defn- uncommitted-changes [{:keys [git-executable root-directory] :as analyzer} paths open-text]
  (-> (repository-root analyzer)
      (task/then
       (fn [repository-root-path]
         (if-not repository-root-path
           (task/resolved {})
           (task/then
            (git/uncommitted-files git-executable root-directory)
            (fn [differing]
              ;; Unsaved text can differ while the file on disk doesn't.
              (let [unsaved-only (filterv #(and (not (contains? differing %)) (open-text %)) paths)]
                (task/then
                 (if (empty? unsaved-only)
                   (task/resolved [])
                   (git/tree-files git-executable root-directory "HEAD" unsaved-only))
                 (fn [last-committed]
                   (compared-with-commit analyzer
                                         (merge (select-keys differing paths)
                                                (into {} (map (juxt :path :blob)) last-committed))
                                         open-text)))))))))
      (task/recover (fn [_error] {}))))

(defn- working-snapshot [analyzer configuration facts changes]
  (let [inputs [configuration (mapv (juxt :path :content-key) facts) changes]
        {built-inputs :inputs built :snapshot} (:working-build @(:known analyzer))]
    (if (= inputs built-inputs)
      built
      (let [snapshot-value (line-changes/with-uncommitted-changes
                            (snapshot/build-snapshot facts {:id working-tree
                                                            :label "Working tree"
                                                            :time (js/Date.now)
                                                            :weights (:weights configuration)
                                                            :include-paths (:include-paths configuration)})
                            changes)]
        (swap! (:known analyzer) assoc :working-build {:inputs inputs :snapshot snapshot-value})
        snapshot-value))))

(defn analyze-working-tree
  "Promise of {:snapshot :notices}, the same snapshot object when nothing
  changed. `open-text` gives the text of unsaved files."
  [analyzer configuration {:keys [on-progress open-text]}]
  (task/then
   (working-tree-paths analyzer configuration)
   (fn [{:keys [own shown]}]
     ;; The cloud's own files come first, so ignored files never crowd them
     ;; out.
     (let [analyzed-paths (vec (take file-limit (concat (sort own) (sort shown))))
           unsaved-text (or open-text (constantly nil))]
       (task/then
        (tree-sitter/parser-for (:bundle-directory analyzer) analyzed-paths)
        (fn [{:keys [parse error]}]
          (task/then (task/all [(working-tree-facts analyzer configuration analyzed-paths on-progress unsaved-text parse)
                                (uncommitted-changes analyzer analyzed-paths unsaved-text)])
                     (fn [[facts-list changes]]
                       {:snapshot (working-snapshot analyzer configuration
                                                    (wanted-facts configuration (marked-ignored facts-list shown))
                                                    changes)
                        :notices (filterv some? [(limit-notice (- (+ (count own) (count shown)) (count analyzed-paths)))
                                                 (parser-notice error)])}))))))))

(defn- commit-facts [analyzer measuring entries parse]
  (let [{:keys [git-executable root-directory]} analyzer
        unparsed-blobs (into []
                             (comp (remove #(cached-facts analyzer (facts-key (:path %) (:blob %) measuring)))
                                   (map :blob)
                                   (distinct))
                             entries)
        remember! (fn [cache-key facts] (remember-history-facts! analyzer cache-key facts))]
    (-> (git/read-blobs git-executable root-directory unparsed-blobs)
        (task/then (fn [texts-by-blob]
                     (facts-of-readings analyzer
                                        (mapv (fn [{:keys [path blob]}] {:path path :content-key blob :text (get texts-by-blob blob)})
                                              entries)
                                        measuring parse remember! nil)))
        (task/then #(filterv some? %)))))

(defn- commit-entries
  "{:kept :shown :analyzed}. :shown are ignored files the viewer chose,
  :analyzed stops at the file limit."
  [configuration tree-entries]
  (let [own? (own-path-predicate configuration)
        shown? (ignored/shown-predicate (shown-paths configuration))
        own-entries (filterv #(own? (:path %)) tree-entries)
        shown-entries (filterv #(and (not (own? (:path %))) (shown? (:path %))) tree-entries)
        kept-entries (into own-entries shown-entries)]
    {:kept kept-entries
     :shown shown-entries
     :analyzed (vec (take file-limit kept-entries))}))

(defn- commit-snapshot [analyzer configuration {:keys [sha subject] committed-at :time} facts]
  (remember-snapshot! analyzer
                      (snapshot/build-snapshot facts
                                               {:id sha
                                                :label subject
                                                :time committed-at
                                                :weights (:weights configuration)
                                                :include-paths (:include-paths configuration)})))

(defn- analyze-commit-entries [analyzer configuration commit {:keys [kept shown analyzed]}]
  (task/then
   (tree-sitter/parser-for (:bundle-directory analyzer) (map :path analyzed))
   (fn [{:keys [parse error]}]
     (task/then (commit-facts analyzer (measuring-options configuration) analyzed parse)
                (fn [facts-list]
                  {:snapshot (commit-snapshot analyzer configuration commit
                                              (wanted-facts configuration (marked-ignored facts-list (map :path shown))))
                   :notices (filterv some? [(limit-notice (- (count kept) (count analyzed)))
                                            (parser-notice error)])})))))

(defn analyze-commit
  "Promise of {:snapshot :notices} for a commit from `history`."
  [analyzer configuration {:keys [sha] :as commit}]
  (if-let [remembered (remembered-snapshot analyzer sha)]
    (task/resolved {:snapshot remembered :notices []})
    (task/then (git/tree-files (:git-executable analyzer) (:root-directory analyzer) sha)
               #(analyze-commit-entries analyzer configuration commit (commit-entries configuration %)))))

(defn- repository-ignored-entries [{:keys [git-executable root-directory]} cloud-rules read?]
  (task/then (task/all [(git/ignored-files git-executable root-directory)
                        (git/working-tree-files git-executable root-directory)])
             (fn [[git-ignored files]]
               (ignored/entries {:git-ignored git-ignored
                                 :files files
                                 :cloud-ignored? #(ignore/ignored? cloud-rules %)
                                 :cloud-folder-ignored? #(ignore/directory-ignored? cloud-rules %)
                                 :read? read?}))))

(defn- folder-ignored-entries
  "Outside git, CodeCloud applies the .gitignore files itself."
  [{:keys [root-directory]} cloud-rules read?]
  (task/then (files/walk-tree root-directory cloud-rules)
             (fn [{:keys [files ignored-folders ignored-files]}]
               (mapv #(assoc % :reason (if (= :git (:reason %)) :cloud (:reason %)))
                     (ignored/entries {:git-ignored (into ignored-folders ignored-files)
                                       :files files
                                       :cloud-ignored? (constantly false)
                                       :cloud-folder-ignored? (constantly false)
                                       :read? read?})))))

(defn- top-ignored-entries [analyzer configuration]
  (let [cloud-rules (configured-rule-sets configuration)
        read? (config/source-path-predicate configuration)]
    (task/then (repository-root analyzer)
               (fn [repository-root-path]
                 (if repository-root-path
                   (repository-ignored-entries analyzer cloud-rules read?)
                   (folder-ignored-entries analyzer cloud-rules read?))))))

(defn ignored-entries
  "Promise of {:entries :more} for `folder`, which ends in a slash or is
  \"\" for the cloud's own."
  [analyzer configuration folder]
  (let [most-listed 400
        listed #(ignored/limited % most-listed)]
    (cond
      (not (ignored/valid-path? folder)) (task/resolved {:entries [] :more 0})

      (ignored/folder-path? folder)
      (task/then (files/folder-children (:root-directory analyzer) (subs folder 0 (dec (count folder))))
                 #(listed (ignored/child-entries folder %)))

      (not= "" folder) (task/resolved {:entries [] :more 0})

      :else (task/then (top-ignored-entries analyzer configuration) listed))))

(defn history
  "Promise of the commits that changed source files, newest first, []
  outside a repository."
  [analyzer configuration limit]
  (task/then (repository-root analyzer)
             (fn [repository-root-path]
               (if repository-root-path
                 (-> (git/commits (:git-executable analyzer) (:root-directory analyzer)
                                  {:limit limit :extensions (config/read-extensions configuration)})
                     (task/recover (fn [_error] [])))
                 []))))

(defn namespace-sources
  "Promise of [{:path :language :text :content-key}]. Working tree text is
  read fresh, so its key may be newer than the snapshot's."
  [analyzer configuration snapshot-value namespace-id open-text]
  (let [{:keys [git-executable root-directory]} analyzer
        measuring (measuring-options configuration)
        file-entries (get-in snapshot-value [:namespaces namespace-id :files])]
    (task/then
     (tree-sitter/parser-for (:bundle-directory analyzer) (map :path file-entries))
     (fn [{:keys [parse]}]
       (let [remember! (if (= working-tree (:id snapshot-value))
                         (fn [cache-key facts] (swap! (:known analyzer) assoc-in [:working-facts cache-key] facts))
                         (fn [cache-key facts] (remember-history-facts! analyzer cache-key facts)))
             source-file (fn [path content-key text]
                           {:path path
                            :language (:language (facts-for analyzer path content-key text measuring parse remember!) :plain)
                            :text (source/normalize-text text)
                            :content-key content-key})]
         (if (= working-tree (:id snapshot-value))
           (task/all
            (map (fn [{:keys [path]}]
                   (task/then (working-text analyzer (or open-text (constantly nil)) path)
                              (fn [text]
                                (let [text (or text "")]
                                  (source-file path (files/content-key text) text)))))
                 file-entries))
           (task/then (git/read-blobs git-executable root-directory (map :content-key file-entries))
                      (fn [texts-by-blob]
                        (mapv (fn [{:keys [path content-key]}]
                                (source-file path content-key (get texts-by-blob content-key "")))
                              file-entries)))))))))
