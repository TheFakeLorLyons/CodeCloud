(ns codecloud.model.resolution
  "Turns imports into the pages they reach, once every file is known. The
  languages bring the resolvers."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.names :as names]
            [codecloud.model.graph :as graph]
            [codecloud.steps :as steps]))

;; The project index

(defn- constructor-name?
  "A C++ constructor or destructor. Its uses are the class's."
  [segments]
  (let [own (peek segments)]
    (and (> (count segments) 1)
         (or (string/starts-with? own "~") (= own (peek (pop segments)))))))

(defn- by-last-part
  "Board::read under \"read\", which is what an including file writes.
  Delayed, since only what a file that counts identifiers includes is asked
  for."
  [& definition-names]
  (delay
   (reduce (fn [by-part definition-name]
             (let [segments (string/split definition-name #"::")]
               (if (constructor-name? segments)
                 by-part
                 (update by-part (peek segments) (fnil conj []) definition-name))))
           {}
           (into [] (comp cat (distinct)) definition-names))))

;; Names shared without an import

(defn- names-by-scope
  "{scope {name path}} of `outlines`. When files define the same name the
  last by path has it, as when R loads a package."
  [outlines scopes-of]
  (reduce (fn [by-scope [scope definition-name path]] (assoc-in by-scope [scope definition-name] path))
          {}
          (for [{:keys [path definition-names] :as file} (sort-by :path (filter (comp seq scopes-of) outlines))
                scope (scopes-of file)
                definition-name definition-names]
            [scope definition-name path])))

;; Resolvers, each from an import to what it reaches

(defn- shared-name-targets [index _path {:keys [scope binds]}]
  (let [path-of (get-in index [:names-by-scope scope] {})]
    (for [[target-path names] (group-by path-of (map :name binds))
          :when target-path]
      {:path target-path :names names})))

(def ^:private shared-resolvers
  {;; An adapter whose :link sees every file leads its own imports.
   :known-file (fn [_index _path {:keys [file]}] file)
   :shared-names shared-name-targets})

(defn- with-resolvers
  "Each adapter's :index is worked out when an import first needs it."
  [adapters index]
  (assoc index :resolvers
         (into {}
               (for [{resolvers :resolvers own-index :index} (cons {:resolvers shared-resolvers} (vals adapters))
                     :let [language-index (delay (cond-> index own-index (merge (own-index index))))]
                     [resolver reach] resolvers]
                 [resolver {:reach reach :language-index language-index}]))))

(defn- outline
  "All of a file that the imports of others may depend on. Resolvers get no
  more than what is :seen."
  [{:keys [path definitions shares-in] :as facts}]
  (let [definition-names (mapv :name definitions)]
    {:path path
     :definition-names definition-names
     :seen (cond-> (merge {:language :plain :unit (graph/node-id facts)}
                          (select-keys facts [:path :language :namespace :default-name :companion :module]))
             (seq shares-in) (assoc :shares-in shares-in :definition-names definition-names))}))

(defn- project-index
  "What resolvers read. A language's :index adds to it."
  [adapters outlines manifests {:keys [include-paths]}]
  (let [each-file's (fn [fact] (into {} (keep (fn [{:keys [path] :as file}] (when-let [value (get file fact)] [path value]))) outlines))]
    (with-resolvers adapters
                    {:file-facts outlines
                     :manifests manifests
                     :include-paths include-paths
                     :paths (into #{} (map :path) outlines)
                     :unit-of (each-file's :unit)
                     :units (into #{} (map :unit) outlines)
                     :default-names (each-file's :default-name)
                     :language-of (each-file's :language)
                     :companion-of (into {} (keep (fn [{:keys [unit companion]}] (when companion [unit companion]))) outlines)
                     :names-by-scope (names-by-scope outlines :shares-in)})))

(defn- targets
  "[{:path} or {:unit}]. An unknown resolver throws."
  [index path {:keys [resolver specifier] :as file-import}]
  (if-let [{:keys [reach language-index]} (get-in index [:resolvers resolver])]
    (let [found (reach @language-index path file-import)]
      (if (string? found) [{:path found}] found))
    (throw (ex-info (str "No resolver named " (pr-str resolver) " for the import of " (pr-str specifier) " in " path)
                    {:resolver resolver :specifier specifier :path path}))))

;; Requirements

(defn- loading-platform
  "The language whose cycles an import counts toward, or nil."
  [kind source-language target-language]
  (let [loads-with (catalog/loading source-language)]
    (when (and (contains? #{:import :source} kind)
               (= loads-with (catalog/loading target-language))
               (not= :allowed (catalog/cycle-severity source-language)))
      loads-with)))

(defn- binds-for
  "A submodule binds as a module, and a script's default by its own name."
  [{:keys [default-names]} {:keys [binds]} {:keys [path names module?]}]
  (let [default-name (get default-names path)]
    (into []
          (comp (filter (fn [bind] (or (nil? names) (some #(= % (:name bind)) names))))
                (map (fn [bind]
                       (cond
                         (and names module?) (assoc bind :name nil)
                         (and default-name (= "default" (:name bind))) (assoc bind :name default-name)
                         :else bind))))
          binds)))

(defn- included-uses [definitions-by-last-part unit identifier-counts]
  (let [by-part (some-> (get definitions-by-last-part unit) deref)
        uses-of (fn [definition-names use-count]
                  (when (pos? use-count)
                    (map (fn [definition-name] [definition-name use-count]) definition-names)))]
    (if (< (count by-part) (count identifier-counts))
      (into {} (mapcat (fn [[part definition-names]] (uses-of definition-names (get identifier-counts part 0)))) by-part)
      (into {} (mapcat (fn [[identifier use-count]] (uses-of (get by-part identifier) use-count))) identifier-counts))))

(defn- included-binds [definitions-by-last-part unit identifier-counts]
  (let [uses (included-uses definitions-by-last-part unit identifier-counts)]
    (if (seq uses) [{:local nil :name nil :uses uses}] [])))

(defn- import-requirements
  "One for each target, or an external one. An importing file that counts
  identifiers, as C does, uses what its targets define. An import with
  :own-names? says where names lead within the file."
  [{:keys [unit-of language-of companion-of definitions-by-last-part] :as index} path identifier-counts file-import]
  (let [source-language (get language-of path)
        found (cond->> (targets index path file-import)
                (not (:own-names? file-import)) (remove #(= path (:path %))))]
    (if (seq found)
      (mapv (fn [{target-path :path unit :unit :as target}]
              (let [target-language (if target-path (get language-of target-path) :clojure)
                    target-unit (or unit (get unit-of target-path))
                    kind (if (and (= :import (:kind file-import)) (= :css target-language) (not= :css source-language))
                           :style
                           (:kind file-import))]
                {:target target-unit
                 :kind kind
                 :platform (loading-platform kind source-language target-language)
                 :specifier (:specifier file-import)
                 :line (:line file-import)
                 :reaches-names? (:reaches-names? file-import)
                 :brings-all? (boolean (or (:brings-all? file-import) (some #(= "*" (:name %)) (:binds file-import))))
                 :binds (into (binds-for index file-import target)
                              (when (and identifier-counts
                                         (or (:brings-all? file-import) (:reaches-names? file-import))
                                         (not= (get unit-of path) (get companion-of target-unit)))
                                (included-binds definitions-by-last-part target-unit identifier-counts)))}))
            found)
      (if (:drop-unresolved? file-import)
        []
        [{:target (:specifier file-import) :kind (:kind file-import) :external? true :specifier (:specifier file-import)
          :line (:line file-import) :binds (mapv #(select-keys % [:local]) (:binds file-import))}]))))

(defn- bind-references [{imported-name :name :keys [uses passed-on?]}]
  (if (and (not passed-on?) imported-name (not= "*" imported-name))
    {imported-name (reduce + 0 (vals uses))}
    (or uses {})))

(defn- requirement-references
  "{target {definition-name use-count}}."
  [requirements]
  (reduce (fn [references {:keys [target binds external?]}]
            (if (or external? (empty? binds))
              references
              (update references target #(merge-with + % (apply merge-with + (map bind-references binds))))))
          {}
          requirements))

(defn- companion-references
  "A caller of Board::read uses Board.cpp through Board.hpp."
  [{:keys [companion-of unit-of definitions-by-last-part]} path identifier-counts requirements]
  (let [own-unit (get unit-of path)]
    (into {}
          (keep (fn [companion]
                  (let [uses (included-uses definitions-by-last-part companion identifier-counts)]
                    (when (seq uses) [companion uses]))))
          (distinct (keep (fn [{:keys [target external?]}]
                            (let [companion (get companion-of target)]
                              (when (and companion (not external?) (not= own-unit companion))
                                companion)))
                          requirements)))))

(defn- resolve-file
  "A Clojure string require that reaches the cloud becomes an interop edge."
  [index {:keys [path imports identifier-counts] :as facts}]
  (if (empty? imports)
    facts
    (let [resolved (mapv (fn [import-entry] [import-entry (import-requirements index path identifier-counts import-entry)]) imports)
          replaced (into #{}
                         (keep (fn [[import-entry requirements]]
                                 (when (and (:replaces-requirement import-entry) (seq requirements))
                                   (:replaces-requirement import-entry))))
                         resolved)
          added (into [] (mapcat second) resolved)
          references (merge-with (partial merge-with +)
                                 (requirement-references added)
                                 (when identifier-counts
                                   (companion-references index path identifier-counts added)))]
      (cond-> (assoc facts :requirements (into (filterv #(not (and (:js-module? %) (contains? replaced (:target %))))
                                                        (:requirements facts))
                                               added))
        (seq references) (update :resolved-references #(merge-with (partial merge-with +) % references))))))

(defn- brought-units
  "The units whose names `unit` passes on, itself first."
  [requirements-of unit]
  (loop [pending [unit]
         brought []]
    (if-let [next-unit (first pending)]
      (if (some #{next-unit} brought)
        (recur (rest pending) brought)
        (recur (concat (rest pending)
                       (keep #(when (and (:brings-all? %) (not (:external? %))) (:target %)) (get requirements-of next-unit)))
               (conj brought next-unit)))
      brought)))

(defn- with-passed-on-uses
  "As a.$ink from _tokens.scss, through an index that forwards it."
  [definitions-by-last-part requirements-of {:keys [requirements identifier-counts] :as facts}]
  (let [direct (into #{(graph/node-id facts)} (map :target) requirements)
        further (into []
                      (comp (remove :external?)
                            (filter #(or (:brings-all? %) (:reaches-names? %)))
                            (mapcat #(brought-units requirements-of (:target %)))
                            (remove direct)
                            (distinct))
                      requirements)
        uses (into {} (keep (fn [unit] (when-let [used (seq (included-uses definitions-by-last-part unit identifier-counts))] [unit (into {} used)]))) further)]
    (cond-> facts
      (seq uses) (update :resolved-references #(merge-with (partial merge-with +) % uses)))))

(defn- sourced-together
  "{path [scope]} for scripts that another sources, which see each other's names."
  [resolved requirements-of]
  (reduce (fn [scopes-of [path scope]] (update scopes-of path (fnil conj []) scope))
          {}
          (for [{:keys [path language]} resolved
                :when (:sourced-share-names? (catalog/language language))
                :let [sourced (remove #{path} (brought-units requirements-of path))]
                :when (> (count sourced) 1)
                sourced-path sourced]
            [sourced-path [:sourced path]])))

(defn- names-brought
  "Names the imports let a file write bare."
  [{:keys [requirements resolved-references]}]
  (let [binds (mapcat :binds requirements)
        qualified (into #{}
                        (for [{:keys [target binds]} requirements
                              {written :local reached :name} binds
                              :when (and written (not= written reached))]
                          [target reached]))]
    (-> #{}
        (into (keep :local) binds)
        (into (comp (remove :local) (mapcat (comp keys :uses))) binds)
        (into (for [[unit uses] resolved-references
                    used-name (keys uses)
                    :when (not (contains? qualified [unit used-name]))]
                used-name)))))

(defn- with-shared-uses
  "Adds a requirement for each file whose names this one uses through its scopes."
  [index scopes {:keys [path identifier-counts] :as facts}]
  (let [brought (names-brought facts)
        path-of (fn [used-name] (some #(get-in index [:names-by-scope % used-name]) scopes))
        uses (reduce-kv (fn [found used-name use-count]
                          (let [target-path (when-not (contains? brought used-name) (path-of used-name))]
                            (cond-> found
                              (and target-path (not= path target-path))
                              (assoc-in [(get-in index [:unit-of target-path]) used-name] use-count))))
                        (sorted-map)
                        identifier-counts)]
    (cond-> facts
      (seq uses) (-> (update :requirements into
                             (for [[unit names-used] uses]
                               {:target unit :kind :shared
                                :binds (vec (for [[used-name use-count] (sort names-used)]
                                              {:local used-name :name used-name :uses {nil use-count}}))}))
                     (update :resolved-references #(merge-with (partial merge-with +) % uses))))))

(defn- by-path [files]
  (into {} (map (fn [{:keys [path] :as file}] [path [file]])) files))

(defn- reaching
  "The step from a file to what its imports reach."
  [before index file-facts]
  (steps/each before [resolve-file index] (by-path file-facts)))

(defn- count-uses [index facts definitions-reached]
  (resolve-file (assoc index :definitions-by-last-part definitions-reached) facts))

(defn- counting
  "The step that resolves a file that counts identifiers once more, with the
  definitions of the pages it turned out to reach."
  [before {:keys [companion-of] :as index} definitions-by-last-part file-facts reached]
  (let [units-reached (fn [path]
                        (mapcat (fn [{:keys [target]}] [target (get companion-of target)])
                                (:requirements (get reached path))))]
    (steps/each before [count-uses index]
                (into {}
                      (comp (filter :identifier-counts)
                            (map (fn [{:keys [path] :as facts}]
                                   [path [facts (select-keys definitions-by-last-part (units-reached path))]])))
                      file-facts))))

(defn- sharing
  "The step that adds what a file uses through its scopes."
  [before index outlines resolved requirements-of]
  (let [together (sourced-together resolved requirements-of)
        index (update index :names-by-scope merge (names-by-scope outlines #(get together (:path %))))]
    (steps/each before [with-shared-uses index]
                (into {}
                      (keep (fn [{:keys [path sees] :as facts}]
                              (when-let [scopes (seq (concat sees (get together path)))]
                                [path [scopes facts]])))
                      resolved))))

(defn resolve-imports
  "{:file-facts} with what each file's imports reach, and the steps that led
  there. `before` is what this gave last time, or nil. `adapters` are those
  of codecloud.languages, `manifests` the project files read beside the
  sources."
  [before adapters file-facts manifests options]
  (let [in-order (fn [results] (into [] (keep #(get results (:path %))) file-facts))
        outlined (steps/each (:outlined before) [outline] (by-path file-facts))
        outlines (in-order (steps/results outlined))
        indexed (steps/whole (:indexed before) [project-index adapters (mapv :seen outlines) manifests options])
        index (:result indexed)
        named (steps/each (:named before) [by-last-part]
                          (update-vals (group-by (comp :unit :seen) outlines) #(mapv :definition-names %)))
        definitions-by-last-part (steps/results named)
        reached (reaching (:reached before) index file-facts)
        facts-reached (steps/results reached)
        counted (counting (:counted before) index definitions-by-last-part file-facts facts-reached)
        resolved (in-order (into facts-reached (steps/results counted)))
        names-marked? #(and (:identifier-counts %) (names/marked? (:language %)))
        requirements-of (into {} (comp (filter names-marked?) (map (juxt graph/node-id :requirements))) resolved)
        passed-on (mapv #(if (names-marked? %) (with-passed-on-uses definitions-by-last-part requirements-of %) %) resolved)
        shared (sharing (:shared before) index outlines passed-on requirements-of)
        facts-shared (steps/results shared)]
    {:file-facts (mapv #(get facts-shared (:path %) %) passed-on)
     :outlined outlined
     :indexed indexed
     :named named
     :reached reached
     :counted counted
     :shared shared}))
