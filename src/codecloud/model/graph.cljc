(ns codecloud.model.graph
  "The page graph: a node for each namespace or file, an edge for each
  dependency between them."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.ns-form :as ns-form]
            [codecloud.model.restriction :as restriction]
            [codecloud.steps :as steps]))

(defn node-id
  "The declared namespace in Clojure, else the path."
  [facts]
  (or (:unit-id facts) (:namespace facts) (:path facts)))

(defn split-qualified-name
  "Splits at the first slash, so clojure.core// is the division function."
  [qualified-name]
  (let [slash-index (string/index-of qualified-name "/")]
    (when (and slash-index (pos? slash-index) (< slash-index (dec (count qualified-name))))
      [(subs qualified-name 0 slash-index) (subs qualified-name (inc slash-index))])))

(defn- merged-tallies [tally-maps]
  (or (apply merge-with + (remove nil? tally-maps)) {}))

(defn- merge-files
  "One node from the files of a unit, in path order. The first gives its language."
  [id facts-list]
  (let [ordered-facts (sort-by :path facts-list)
        primary (first ordered-facts)
        namespace-name (some :namespace ordered-facts)
        definitions (collections/distinct-by
                     :name
                     (mapcat (fn [facts]
                               (map #(assoc % :path (:path facts)) (:definitions facts)))
                             ordered-facts))]
    {:id id
     :name id
     :namespace namespace-name
     :language (:language primary :plain)
     :kind (cond
             namespace-name :namespace
             (= :clojure (:language primary)) :script
             :else :module)
     :doc (some :doc ordered-facts)
     :files (mapv #(select-keys % [:path :language :dialect :line-count :longest-line :wrapped-lines :minimap-rows
                                   :content-key :parse-error :file-role :companion :ignored?])
                  ordered-facts)
     :line-count (reduce + (map :line-count ordered-facts))
     :method-count (reduce + (map #(:method-count % 0) ordered-facts))
     :requirements (vec (distinct (mapcat :requirements ordered-facts)))
     :definitions definitions
     :references (merged-tallies (map :references ordered-facts))
     :local-references (merged-tallies (map :local-references ordered-facts))
     :unresolved (merged-tallies (map :unresolved ordered-facts))
     :resolved-references (apply merge-with (partial merge-with +) {} (keep :resolved-references ordered-facts))
     :pages-meant (into {} (mapcat :pages-meant) ordered-facts)
     :hotspots (into []
                     (mapcat (fn [facts] (map #(assoc % :path (:path facts)) (:measured-forms facts))))
                     ordered-facts)
     :flag-counts (merged-tallies (map :flag-counts ordered-facts))}))

(defn- referred-whole
  "The pages whose names may stand unresolved in this one, by :refer :all."
  [{:keys [id requirements unresolved]} nodes-by-id]
  (into []
        (comp (filter :refer-all?)
              (remove #(= id (:target %)))
              (keep #(get nodes-by-id (:target %))))
        (when (seq unresolved) requirements)))

(defn- resolve-references
  "{target-id {definition-name use-count}}. `languages` has every page."
  [languages {source-id :id :as node} referred-nodes]
  (let [another? #(and (contains? languages %) (not= source-id %))
        qualified (reduce-kv (fn [resolved qualified-name reference-count]
                               (let [[target-id definition-name] (split-qualified-name qualified-name)]
                                 (if (another? target-id)
                                   (update-in resolved [target-id definition-name] (fnil + 0) reference-count)
                                   resolved)))
                             {}
                             (:references node))
        names-referred (mapv (fn [{:keys [id definitions]}] [id (into #{} (map :name) definitions)]) referred-nodes)]
    (merge-with (partial merge-with +)
                (reduce-kv (fn [resolved unqualified-name reference-count]
                             (if-let [target-id (some (fn [[id names]] (when (contains? names unqualified-name) id))
                                                      names-referred)]
                               (update-in resolved [target-id unqualified-name] (fnil + 0) reference-count)
                               resolved))
                           qualified
                           (:unresolved node))
                (into {} (filter (comp another? key)) (:resolved-references node)))))

(defn- edge-kind [requirements]
  (if (every? :alias-only? requirements)
    :alias
    (or (some :kind (remove :alias-only? requirements)) :load)))

(defn- requirement-edges
  ":load-platforms says where the source waits for its target.
  :require-macros never makes a cycle."
  [languages {:keys [id requirements]}]
  (let [by-target (group-by :target
                            (filter #(and (not (:js-module? %))
                                          (not (:external? %))
                                          (contains? languages (:target %)))
                                    requirements))]
    (into []
          (comp (map (fn [[target-id requirements]]
                       {:from id
                        :to target-id
                        :kind (edge-kind requirements)
                        :load-platforms (into (sorted-set)
                                              (comp (remove :alias-only?)
                                                    (remove :macros?)
                                                    (keep :platform))
                                              requirements)}))
                (remove (fn [{:keys [from to load-platforms]}]
                          (and (= from to) (empty? load-platforms)))))
          by-target)))

(defn- edges-from
  "A page's own edges, by target."
  [languages {:keys [id] :as node} referred-nodes]
  (let [resolved (resolve-references languages node referred-nodes)
        required-edges (requirement-edges languages node)
        implicit-targets (reduce dissoc resolved (map :to required-edges))
        loading (comp catalog/loading languages)]
    (->> (for [target-id (keys implicit-targets)]
           {:from id :to target-id :kind :implicit :load-platforms #{}})
         (into required-edges)
         (map (fn [{:keys [to] :as edge}]
                (let [uses (get resolved to)]
                  (cond-> (assoc edge :reference-count (reduce + 0 (vals uses)))
                    (seq uses) (assoc :uses uses)
                    (not= (loading id) (loading to)) (assoc :cross-language? true)))))
         (sort-by :to)
         vec)))

(defn- names-required
  "{:aliases {alias page} :refers {name [page name-there]} :refer-all
  [page]}. A namespace is an alias too when its name leads elsewhere."
  [requirements pages-meant]
  {:aliases (merge pages-meant (ns-form/alias-table requirements))
   :refers (ns-form/refer-table requirements)
   :refer-all (into [] (comp (filter :refer-all?) (map :target) (distinct)) requirements)})

(defn- names-imported
  "{:imported-names {local {:page id :name definition}} :imported-pages
  [id] :outside-names #{local}}. A local without a :name stands for the
  page. An imported page gives all its names, as #include does."
  [languages requirements]
  (let [{reached true outside false} (group-by #(and (not (:external? %)) (contains? languages (:target %))) requirements)
        outside-names (into #{} (comp (mapcat :binds) (keep :local)) outside)]
    {:imported-names (into {}
                           (for [{:keys [target binds]} reached
                                 {:keys [local] imported-name :name} binds
                                 :when (and local (not= "*" imported-name))]
                             [local {:page target :name imported-name}]))
     :imported-pages (into [] (comp (filter :brings-all?) (map :target) (distinct)) reached)
     :outside-names outside-names}))

(defn- finish-node [languages {:keys [id requirements local-references pages-meant] :as node} incoming outgoing]
  (let [from-elsewhere (remove #(= id (:from %)) incoming)
        uses (apply merge-with + {} (keep :uses from-elsewhere))
        count-uses (fn [{definition-name :name :as definition}]
                     (assoc definition
                            :inbound-count (get uses definition-name 0)
                            :local-count (get local-references definition-name 0)))]
    (-> node
        (assoc :requires (mapv :to outgoing)
               :required-by (mapv :from from-elsewhere)
               :external-requires (vec (into (sorted-set)
                                             (comp (map :target) (remove #(contains? languages %)))
                                             requirements))
               :inbound-references (restriction/inbound-references id incoming))
        (merge (if (= :clojure (:language node))
                 (names-required requirements pages-meant)
                 (names-imported languages requirements)))
        (update :definitions #(mapv count-uses %))
        (dissoc :references :local-references :unresolved :requirements :resolved-references :pages-meant))))

(defn build-graph
  "{:nodes {id node} :edges [edge]} from every file's facts, with the steps
  that led there. `before` is the last graph, or nil."
  [before file-facts]
  (let [units (steps/each (:units before) [merge-files]
                          (into {} (map (fn [[id facts-list]] [id [id facts-list]])) (group-by node-id file-facts)))
        nodes-by-id (steps/results units)
        languages (update-vals nodes-by-id :language)
        leaving (steps/each (:leaving before) [edges-from languages]
                            (update-vals nodes-by-id (fn [node] [node (referred-whole node nodes-by-id)])))
        outgoing-by-id (steps/results leaving)
        edges (into [] (mapcat outgoing-by-id) (sort (keys outgoing-by-id)))
        incoming-by-id (group-by :to edges)
        finished (steps/each (:finished before) [finish-node languages]
                             (into {}
                                   (map (fn [[id node]] [id [node (get incoming-by-id id) (get outgoing-by-id id)]]))
                                   nodes-by-id))]
    {:nodes (steps/results finished)
     :edges edges
     :units units
     :leaving leaving
     :finished finished}))
