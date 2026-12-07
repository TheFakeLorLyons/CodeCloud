(ns codecloud.model.graph
  "The page graph: a node for each namespace, script, or file, and an edge
  for each internal dependency, its :kind :load, :alias, :implicit, or the
  import's kind, :cross-language? between families."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.ns-form :as ns-form]
            [codecloud.model.restriction :as restriction]))

(defn node-id
  "The node a file belongs to, its unit, which for Clojure is the declared
  namespace and else the path."
  [facts]
  (or (:unit-id facts) (:namespace facts) (:path facts)))

(defn split-qualified-name
  "[namespace name] from \"ns/name\", split at the first slash, which keeps
  clojure.core// as the division function."
  [qualified-name]
  (let [slash-index (string/index-of qualified-name "/")]
    (when (and slash-index (pos? slash-index) (< slash-index (dec (count qualified-name))))
      [(subs qualified-name 0 slash-index) (subs qualified-name (inc slash-index))])))

(defn- merged-tallies [tally-maps]
  (or (apply merge-with + (remove nil? tally-maps)) {}))

(defn- merge-files
  "One node from every file of the same unit, in path order, the first
  giving the node its language. A C or C++ file keeps its :file-role and
  any :companion."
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
     :name (or namespace-name id)
     :language (:language primary :plain)
     :kind (cond
             namespace-name :namespace
             (= :clojure (:language primary)) :script
             :else :module)
     :doc (some :doc ordered-facts)
     :files (mapv #(select-keys % [:path :language :dialect :line-count :longest-line :wrapped-lines :content-key
                                   :parse-error :file-role :companion :ignored?])
                  ordered-facts)
     :line-count (reduce + (map :line-count ordered-facts))
     :method-count (reduce + (map #(:method-count % 0) ordered-facts))
     :requirements (vec (distinct (mapcat :requirements ordered-facts)))
     :definitions definitions
     :references (merged-tallies (map :references ordered-facts))
     :local-references (merged-tallies (map :local-references ordered-facts))
     :unresolved (merged-tallies (map :unresolved ordered-facts))
     :resolved-references (apply merge-with (partial merge-with +) {} (keep :resolved-references ordered-facts))
     :hotspots (into []
                     (mapcat (fn [facts] (map #(assoc % :path (:path facts)) (:measured-forms facts))))
                     ordered-facts)
     :flag-counts (merged-tallies (map :flag-counts ordered-facts))}))

(defn- defined-names [node]
  (into #{} (map :name) (:definitions node)))

(defn- resolve-references
  "Target node id to {definition-name use-count} for one node. Names from
  :refer :all resolve against the referred namespaces."
  [node nodes-by-id names-by-id]
  (let [source-id (:id node)
        qualified (reduce-kv (fn [resolved qualified-name reference-count]
                               (if-let [[target-id definition-name] (split-qualified-name qualified-name)]
                                 (if (and (contains? nodes-by-id target-id) (not= target-id source-id))
                                   (update-in resolved [target-id definition-name] (fnil + 0) reference-count)
                                   resolved)
                                 resolved))
                             {}
                             (:references node))
        refer-all-targets (into []
                                (comp (filter :refer-all?)
                                      (map :target)
                                      (filter #(contains? nodes-by-id %))
                                      (remove #(= % source-id)))
                                (:requirements node))]
    (merge-with (partial merge-with +)
                (reduce-kv (fn [resolved unqualified-name reference-count]
                             (if-let [target-id (some #(when (contains? (get names-by-id %) unqualified-name) %)
                                                      refer-all-targets)]
                               (update-in resolved [target-id unqualified-name] (fnil + 0) reference-count)
                               resolved))
                           qualified
                           (:unresolved node))
                (into {}
                      (filter (fn [[target-id]] (and (contains? nodes-by-id target-id) (not= target-id source-id))))
                      (:resolved-references node)))))

(defn- edge-kind [requirements]
  (if (every? :alias-only? requirements)
    :alias
    (or (some :kind (remove :alias-only? requirements)) :load)))

(defn- requirement-edges
  "Edges from a node's requirements. :load-platforms lists where the
  source waits for its target; :require-macros never forms a cycle."
  [node nodes-by-id]
  (let [by-target (group-by :target
                            (filter #(and (not (:js-module? %))
                                          (not (:external? %))
                                          (contains? nodes-by-id (:target %)))
                                    (:requirements node)))]
    (into []
          (comp (map (fn [[target-id requirements]]
                       {:from (:id node)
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

(defn- graph-edges
  "Every edge of the graph, sorted by its ends, with its :reference-count
  and, when it has any, the :uses of each definition it reaches."
  [nodes-by-id resolved-by-id]
  (let [required-edges (into [] (mapcat #(requirement-edges % nodes-by-id)) (vals nodes-by-id))
        required-pairs (into #{} (map (juxt :from :to)) required-edges)
        implicit-edges (for [[source-id targets] resolved-by-id
                             target-id (keys targets)
                             :when (not (contains? required-pairs [source-id target-id]))]
                         {:from source-id :to target-id :kind :implicit :load-platforms #{}})]
    (->> (concat required-edges implicit-edges)
         (map (fn [{:keys [from to] :as edge}]
                (let [uses (get-in resolved-by-id [from to])]
                  (cond-> (assoc edge :reference-count (reduce + 0 (vals uses)))
                    (seq uses) (assoc :uses uses)))))
         (map (fn [{:keys [from to] :as edge}]
                (cond-> edge
                  (not= (catalog/loading (get-in nodes-by-id [from :language]))
                        (catalog/loading (get-in nodes-by-id [to :language])))
                  (assoc :cross-language? true))))
         (sort (fn [edge other]
                 (let [by-source (compare (:from edge) (:from other))]
                   (if (zero? by-source) (compare (:to edge) (:to other)) by-source))))
         vec)))

(defn- inbound-by-definition
  "{target-id {definition-name use-count}} for the uses each node's
  definitions have from other nodes."
  [resolved-by-id]
  (reduce (fn [tallies [_source-id targets]]
            (reduce-kv (fn [tallies target-id counts]
                         (update tallies target-id #(merge-with + % counts)))
                       tallies
                       targets))
          {}
          resolved-by-id))

(defn- names-reached
  "How a Clojure node names other namespaces' definitions, from its
  requirements: {:aliases {alias namespace} :refers {name qualified-name}
  :refer-all [namespace]}."
  [requirements]
  {:aliases (ns-form/alias-table requirements)
   :refers (ns-form/refer-table requirements)
   :refer-all (into [] (comp (filter :refer-all?) (map :target) (distinct)) requirements)})

(defn- finish-node
  "`node` with what only the whole graph can tell, its neighbors, its
  outside requires, and the uses of it and of each of its definitions. A
  Clojure node also keeps the names its requirements reach."
  [{:keys [id] :as node} {:keys [incoming outgoing inbound nodes-by-id]}]
  (let [from-elsewhere (remove #(= id (:from %)) incoming)
        own-inbound (get inbound id)
        count-uses (fn [definition]
                     (assoc definition
                            :inbound-count (get own-inbound (:name definition) 0)
                            :local-count (get (:local-references node) (:name definition) 0)))]
    (-> node
        (assoc :requires (vec (sort (distinct (map :to outgoing))))
               :required-by (vec (sort (distinct (map :from from-elsewhere))))
               :external-requires (vec (into (sorted-set)
                                             (comp (map :target) (remove #(contains? nodes-by-id %)))
                                             (:requirements node)))
               :inbound-references (restriction/inbound-references id incoming))
        (cond-> (= :clojure (:language node)) (merge (names-reached (:requirements node))))
        (update :definitions #(mapv count-uses %))
        (dissoc :references :local-references :unresolved :requirements :resolved-references))))

(defn build-graph
  "{:nodes {id node} :edges [edge]} for file facts, nodes gaining
  :requires, :required-by, :external-requires, and reference counts."
  [file-facts]
  (let [nodes-by-id (into {}
                          (map (fn [[id facts-list]] [id (merge-files id facts-list)]))
                          (group-by node-id file-facts))
        names-by-id (into {} (map (fn [[id node]] [id (defined-names node)])) nodes-by-id)
        resolved-by-id (into {}
                             (map (fn [[id node]] [id (resolve-references node nodes-by-id names-by-id)]))
                             nodes-by-id)
        edges (graph-edges nodes-by-id resolved-by-id)
        incoming-by-id (group-by :to edges)
        outgoing-by-id (group-by :from edges)
        inbound (inbound-by-definition resolved-by-id)]
    {:nodes (into {}
                  (map (fn [[id node]]
                         [id (finish-node node {:incoming (get incoming-by-id id)
                                                :outgoing (get outgoing-by-id id)
                                                :inbound inbound
                                                :nodes-by-id nodes-by-id})]))
                  nodes-by-id)
     :edges edges}))
