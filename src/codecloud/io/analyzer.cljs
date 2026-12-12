(ns codecloud.io.analyzer
  "Analyzes a cloud's root as its working tree or at any commit. Facts are
  cached by path and content, so only changed files parse again, and a
  working-tree file whose stamp has not changed is not read again."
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
            [codecloud.model.source :as source]))

(def working-tree
  "Snapshot id of the files as they are on disk."
  :working-tree)

(def file-limit
  "Most source files one snapshot analyzes, so the editor stays
  responsive. Larger trees are cut short with a notice."
  6000)

(defn create-analyzer
  "Analysis state for the directory `root-directory`. Given the bundle's
  `bundle-directory`, it reads C and C++ with the grammars there and
  spreads large readings across the threads whose script sits there."
  [{:keys [root-directory git-executable bundle-directory]}]
  {:root-directory root-directory
   :git-executable (or git-executable "git")
   :bundle-directory bundle-directory
   :repository-root (atom ::unknown)
   :working-facts (atom {})
   :history-facts (atom {:recent {} :older {}})
   :stamps (atom {})
   :working-build (atom nil)
   :snapshots (atom {:order [] :by-id {}})})

(defn repository-root
  "Resolves to the enclosing git repository's top-level directory, or nil.
  The answer is cached for the analyzer's lifetime."
  [{:keys [git-executable root-directory] :as analyzer}]
  (let [known @(:repository-root analyzer)]
    (if (not= ::unknown known)
      (task/resolved known)
      (task/then (git/repository-root git-executable root-directory)
                 (fn [found-root]
                   (reset! (:repository-root analyzer) found-root)
                   found-root)))))

(defn read-configuration
  "Resolves to {:config :problems}, the configuration read from the
  defaults, then deps.edn's :codecloud/config, then the cloud file's
  text, each overriding the last."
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

(defn- own-path-predicate
  "Predicate for the paths a configuration reads of its own accord, by
  name, :include, and :ignore. Git's own ignore rules apply separately."
  [configuration]
  (let [scope (selection/compile-selection {:include (:include configuration)
                                            :ignore (concat config/always-ignored (:ignore configuration))})
        source-path? (config/source-path-predicate configuration)]
    (fn [path]
      (and (source-path? path)
           (selection/selected? scope path)))))

(defn- shown-paths
  "The paths under :shown-ignored that stay inside the cloud's folder,
  ignored folders and files the viewer chose to see."
  [configuration]
  (ignored/chosen-paths (:shown-ignored configuration)))

(defn wanted-path-predicate
  "Predicate for the paths a configuration analyzes, its own by name,
  :include, and :ignore, and those inside :shown-ignored. Git's own ignore
  rules apply separately."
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
  "Facts remembered under `cache-key`, ::skipped for a file read before and
  left out, or nil for one never read."
  [analyzer cache-key]
  (let [{:keys [recent older]} @(:history-facts analyzer)]
    (or (get @(:working-facts analyzer) cache-key)
        (get recent cache-key)
        (get older cache-key))))

(defn- remember-history-facts!
  "Keeps facts read from history in the newer generation. Once that one
  fills it becomes the older, and the older is let go."
  [analyzer cache-key facts]
  (let [generation-limit 20000]
    (swap! (:history-facts analyzer)
           (fn [{:keys [recent older]}]
             (if (< (count recent) generation-limit)
               {:recent (assoc recent cache-key facts) :older older}
               {:recent {cache-key facts} :older recent})))))

(defn- unless-skipped [facts]
  (when-not (= ::skipped facts) facts))

(defn- marked
  "Facts `languages/analyze-file` gave for a text with `content-key`,
  marked with it, or ::skipped for a file left out."
  [facts content-key]
  (if facts (assoc facts :content-key content-key) ::skipped))

(defn- analyzed-here
  "Facts of `text`, the file at `path`, read on this thread."
  [path content-key text measuring parse]
  (marked (languages/analyze-file path text (assoc measuring :parse-tree parse)) content-key))

(defn- facts-for
  "Facts for one file, nil when left out or unreadable, cached or read
  from `text`. `remember!` gets each cache entry used."
  [analyzer path content-key text measuring parse remember!]
  (let [cache-key (facts-key path content-key measuring)
        found (or (cached-facts analyzer cache-key)
                  (when text (analyzed-here path content-key text measuring parse)))]
    (when found
      (remember! cache-key found)
      (unless-skipped found))))

(defn- analyzed-facts
  "Resolves to the facts of each of `readings`, files the caches lack. Many
  files spread across threads, and few, or all when a thread fails, read
  here, letting the event loop turn every few files. `on-progress` hears
  now and then how many are done."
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
  "Resolves to the facts of each of `readings`, nil where left out or
  unreadable. A reading is {:path :content-key :text}, with :facts in
  place of :text when its file's stamp shows them known, or nil for a
  file unread. `remember!` gets each cache entry used."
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

(defn- wanted-facts
  "The facts of `facts-list` the configuration keeps, a file shown though
  ignored kept whatever its language."
  [configuration facts-list]
  (filterv #(and % (or (:manifest %) (:ignored? %) (config/language-wanted? configuration (:language %)))) facts-list))

(defn- marked-ignored
  "`facts-list` with the facts of `shown-paths`, files read only because
  the viewer chose to see them, marked :ignored?."
  [facts-list shown]
  (let [shown? (set shown)]
    (mapv #(if (and % (shown? (:path %))) (assoc % :ignored? true) %) facts-list)))

(defn- remember-snapshot!
  "Keeps recent commit snapshots so scrubbing back and forth through
  history does not rebuild them."
  [analyzer built-snapshot]
  (let [snapshot-limit 80]
    (swap! (:snapshots analyzer)
           (fn [{:keys [order by-id]}]
             (let [order (conj (vec (remove #(= % (:id built-snapshot)) order)) (:id built-snapshot))
                   evicted (drop-last snapshot-limit order)]
               {:order (vec (take-last snapshot-limit order))
                :by-id (apply dissoc (assoc by-id (:id built-snapshot) built-snapshot) evicted)})))
    built-snapshot))

(defn forget-snapshots!
  "Drops remembered snapshots and file stamps, so the next reading builds
  afresh, for example after the configuration changed."
  [analyzer]
  (reset! (:snapshots analyzer) {:order [] :by-id {}})
  (reset! (:working-build analyzer) nil)
  (reset! (:stamps analyzer) {}))

(defn remembered-snapshot [analyzer sha]
  (get-in @(:snapshots analyzer) [:by-id sha]))

(defn- limit-notice [skipped-count]
  (when (pos? skipped-count)
    (str "Read the first " file-limit " source files and skipped " skipped-count
         " more. Folders under :ignore in the cloud file focus it.")))

(defn- shown-files
  "Resolves to the files the viewer chose to see though ignored, each
  chosen file that exists and every file inside each chosen folder."
  [{:keys [root-directory]} configuration]
  (task/then (task/all (for [chosen (shown-paths configuration)]
                         (if (ignored/folder-path? chosen)
                           (files/files-under root-directory (subs chosen 0 (dec (count chosen))))
                           (task/then (files/stamp (files/absolute-path root-directory chosen))
                                      (fn [stamp] (if stamp [chosen] []))))))
             (fn [found] (vec (distinct (apply concat found))))))

(defn- working-tree-paths
  "Resolves to {:own :shown}, the paths the configuration reads and those
  read besides because the viewer chose to see them though ignored."
  [analyzer configuration]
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

(defn- working-text
  "Resolves to the text of the working tree file at `path`, which is what
  `open-text` holds for a file with unsaved changes, else what is on
  disk, or nil when unreadable."
  [analyzer open-text path]
  (if-let [text (open-text path)]
    (task/resolved text)
    (files/read-text (files/absolute-path (:root-directory analyzer) path))))

(defn- working-file-reading
  "Resolves to the reading of the working tree file at `path`. A file whose
  stamp is unchanged is not read again, its reading carrying the facts
  known, unless its last reading came within seconds of a change, which a
  coarse clock could hide."
  [analyzer path measuring open-text]
  (if-let [text (open-text path)]
    (task/resolved {:path path :content-key (files/content-key text) :text text})
    (let [file-path (files/absolute-path (:root-directory analyzer) path)
          stamped-at (js/Date.now)
          settle-milliseconds 3000]
      (task/then
       (files/stamp file-path)
       (fn [stamp]
         (let [known (get @(:stamps analyzer) path)
               known-facts (when (and stamp (:settled? known) (= stamp (:stamp known)))
                             (cached-facts analyzer (facts-key path (:content-key known) measuring)))]
           (cond
             (nil? stamp) nil
             known-facts {:path path :content-key (:content-key known) :facts known-facts}
             :else (task/then (files/read-text file-path)
                              (fn [text]
                                (when text
                                  (let [content-key (files/content-key text)]
                                    (swap! (:stamps analyzer) assoc path
                                           {:stamp stamp
                                            :content-key content-key
                                            :settled? (> (- stamped-at (first stamp)) settle-milliseconds)})
                                    {:path path :content-key content-key :text text})))))))))))

(defn- working-tree-facts
  "Resolves to the facts of each of `paths`, nil where unreadable. The
  cache keeps only the facts this reading used."
  [analyzer configuration paths on-progress open-text parse]
  (let [parallel-reads 16
        measuring (measuring-options configuration)
        used (atom {})
        remember! (fn [cache-key facts] (swap! used assoc cache-key facts))]
    (-> (task/map-limited parallel-reads #(working-file-reading analyzer % measuring open-text) paths)
        (task/then #(facts-of-readings analyzer % measuring parse remember! on-progress))
        (task/then (fn [facts-list]
                     (reset! (:working-facts analyzer) @used)
                     (swap! (:stamps analyzer) select-keys paths)
                     facts-list)))))

(defn- compared-with-commit
  "Resolves to {path {:changed-lines :base-key :base-text}} for those of
  `committed`, {path blob}, whose lines differ now."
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
                      changed-lines (line-changes/changed-line-count
                                     (source/split-lines base-text)
                                     (source/split-lines (source/normalize-text text)))]
                  (when (pos? changed-lines)
                    [path {:changed-lines changed-lines
                           :base-key (or blob "new")
                           :base-text base-text}]))))))
         committed)
        (fn [entries] (into {} (filter some?) entries)))))))

(defn- uncommitted-changes
  "What `compared-with-commit` finds among the analyzed `paths`, or {} outside
  a repository or when git cannot say."
  [{:keys [git-executable root-directory] :as analyzer} paths open-text]
  (-> (repository-root analyzer)
      (task/then
       (fn [repository-root-path]
         (if-not repository-root-path
           (task/resolved {})
           (task/then
            (git/uncommitted-files git-executable root-directory)
            (fn [differing]
              ;; Unsaved text can differ while the file on disk does not.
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

(defn- working-snapshot
  "The working tree's snapshot of `facts` and `changes`, the one built last
  when it read the same of both with the same configuration."
  [analyzer configuration facts changes]
  (let [inputs [configuration (mapv (juxt :path :content-key) facts) changes]
        {built-inputs :inputs built :snapshot} @(:working-build analyzer)]
    (if (= inputs built-inputs)
      built
      (let [snapshot-value (line-changes/with-uncommitted-changes
                            (snapshot/build-snapshot facts {:id working-tree
                                                            :label "Working tree"
                                                            :time (js/Date.now)
                                                            :weights (:weights configuration)
                                                            :include-paths (:include-paths configuration)})
                            changes)]
        (reset! (:working-build analyzer) {:inputs inputs :snapshot snapshot-value})
        snapshot-value))))

(defn analyze-working-tree
  "Resolves to {:snapshot :notices}, the last reading's very snapshot when
  nothing changed. `open-text` gives the text of files with unsaved
  changes."
  [analyzer configuration {:keys [on-progress open-text]}]
  (task/then
   (working-tree-paths analyzer configuration)
   (fn [{:keys [own shown]}]
     ;; The cloud's own files come first, so files shown though ignored
     ;; never crowd them out.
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

(defn- commit-facts
  "Resolves to the facts of each of `entries`, {:path :blob}, from the
  caches, or parsed from blobs read out of git in one batch."
  [analyzer measuring entries parse]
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
  "The files of a commit's tree the cloud reads, as {:kept :shown
  :analyzed}: its own files and those shown though ignored, kept, and the
  first of them up to the file limit, analyzed."
  [configuration tree-entries]
  (let [own? (own-path-predicate configuration)
        shown? (ignored/shown-predicate (shown-paths configuration))
        own-entries (filterv #(own? (:path %)) tree-entries)
        shown-entries (filterv #(and (not (own? (:path %))) (shown? (:path %))) tree-entries)
        kept-entries (into own-entries shown-entries)]
    {:kept kept-entries
     :shown shown-entries
     :analyzed (vec (take file-limit kept-entries))}))

(defn- commit-snapshot
  "The snapshot of `commit` built from `facts`, remembered under its sha."
  [analyzer configuration {:keys [sha subject] committed-at :time} facts]
  (remember-snapshot! analyzer
                      (snapshot/build-snapshot facts
                                               {:id sha
                                                :label subject
                                                :time committed-at
                                                :weights (:weights configuration)
                                                :include-paths (:include-paths configuration)})))

(defn- analyze-commit-entries
  "Resolves to {:snapshot :notices} for the entries of `commit` the cloud
  reads."
  [analyzer configuration commit {:keys [kept shown analyzed]}]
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
  "Resolves to {:snapshot :notices} for the files of `commit`, a map from
  the history with :sha, :subject, and :time."
  [analyzer configuration {:keys [sha] :as commit}]
  (if-let [remembered (remembered-snapshot analyzer sha)]
    (task/resolved {:snapshot remembered :notices []})
    (task/then (git/tree-files (:git-executable analyzer) (:root-directory analyzer) sha)
               #(analyze-commit-entries analyzer configuration commit (commit-entries configuration %)))))

(defn- repository-ignored-entries
  "Resolves to what git and the cloud file leave out of a repository's
  working tree."
  [{:keys [git-executable root-directory]} cloud-rules read?]
  (task/then (task/all [(git/ignored-files git-executable root-directory)
                        (git/working-tree-files git-executable root-directory)])
             (fn [[git-ignored files]]
               (ignored/entries {:git-ignored git-ignored
                                 :files files
                                 :cloud-ignored? #(ignore/ignored? cloud-rules %)
                                 :cloud-folder-ignored? #(ignore/directory-ignored? cloud-rules %)
                                 :read? read?}))))

(defn- folder-ignored-entries
  "Resolves to what each .gitignore and the cloud file leave out of a
  folder outside git. CodeCloud applies the rules itself there, so
  whatever they leave out, CodeCloud left out."
  [{:keys [root-directory]} cloud-rules read?]
  (task/then (files/walk-tree root-directory cloud-rules)
             (fn [{:keys [files ignored-folders ignored-files]}]
               (mapv #(assoc % :reason (if (= :git (:reason %)) :cloud (:reason %)))
                     (ignored/entries {:git-ignored (into ignored-folders ignored-files)
                                       :files files
                                       :cloud-ignored? (constantly false)
                                       :cloud-folder-ignored? (constantly false)
                                       :read? read?})))))

(defn- top-ignored-entries
  "Resolves to what the cloud leaves out of its own folder, read through
  git in a repository and walked otherwise."
  [analyzer configuration]
  (let [cloud-rules (configured-rule-sets configuration)
        read? (config/source-path-predicate configuration)]
    (task/then (repository-root analyzer)
               (fn [repository-root-path]
                 (if repository-root-path
                   (repository-ignored-entries analyzer cloud-rules read?)
                   (folder-ignored-entries analyzer cloud-rules read?))))))

(defn ignored-entries
  "Resolves to {:entries :more} for what the cloud leaves out inside
  `folder`, ending in a slash, or \"\" for the cloud's folder: up to a few
  hundred {:path :folder? :reason} and how many more there were."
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
  "Resolves to recent commits that changed source files, newest first, or
  an empty vector outside a git repository."
  [analyzer configuration limit]
  (task/then (repository-root analyzer)
             (fn [repository-root-path]
               (if repository-root-path
                 (-> (git/commits (:git-executable analyzer) (:root-directory analyzer)
                                  {:limit limit :extensions (config/read-extensions configuration)})
                     (task/recover (fn [_error] [])))
                 []))))

(defn namespace-sources
  "Resolves to one page's files as [{:path :language :text :content-key}].
  Working tree text is read fresh, from `open-text` for files with unsaved
  changes, so its content key may be newer than the snapshot's."
  [analyzer configuration snapshot-value namespace-id open-text]
  (let [{:keys [git-executable root-directory]} analyzer
        measuring (measuring-options configuration)
        file-entries (get-in snapshot-value [:namespaces namespace-id :files])]
    (task/then
     (tree-sitter/parser-for (:bundle-directory analyzer) (map :path file-entries))
     (fn [{:keys [parse]}]
       (let [remember! (if (= working-tree (:id snapshot-value))
                         (fn [cache-key facts] (swap! (:working-facts analyzer) assoc cache-key facts))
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
