(ns codecloud.model.graph
  "The page graph: a node for each namespace or file, an edge for each
  dependency between them."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.ns-form :as ns-form]
            [codecloud.model.restriction :as restriction]))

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
     :name (or namespace-name id)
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
     :hotspots (into []
                     (mapcat (fn [facts] (map #(assoc % :path (:path facts)) (:measured-forms facts))))
                     ordered-facts)
     :flag-counts (merged-tallies (map :flag-counts ordered-facts))}))

(defn- defined-names [node]
  (into #{} (map :name) (:definitions node)))

(defn- resolve-references
  "{target-id {definition-name use-count}}."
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
  ":load-platforms says where the source waits for its target.
  :require-macros never makes a cycle."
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

(defn- graph-edges [nodes-by-id resolved-by-id]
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

(defn- inbound-by-definition [resolved-by-id]
  (reduce (fn [tallies [_source-id targets]]
            (reduce-kv (fn [tallies target-id counts]
                         (update tallies target-id #(merge-with + % counts)))
                       tallies
                       targets))
          {}
          resolved-by-id))

(defn- names-required
  "{:aliases {alias namespace} :refers {name qualified-name} :refer-all
  [namespace]}."
  [requirements]
  {:aliases (ns-form/alias-table requirements)
   :refers (ns-form/refer-table requirements)
   :refer-all (into [] (comp (filter :refer-all?) (map :target) (distinct)) requirements)})

(defn- names-imported
  "{:imported-names {local {:page id :name definition}} :imported-pages
  [id] :outside-names #{local}}. A local without a :name stands for the
  page. An imported page gives all its names, as #include does."
  [requirements nodes-by-id]
  (let [{reached true outside false} (group-by #(and (not (:external? %)) (contains? nodes-by-id (:target %))) requirements)
        outside-names (into #{} (comp (mapcat :binds) (keep :local)) outside)]
    {:imported-names (into {}
                           (for [{:keys [target binds]} reached
                                 {:keys [local] imported-name :name} binds
                                 :when (and local (not= "*" imported-name))]
                             [local {:page target :name imported-name}]))
     :imported-pages (into [] (comp (filter :brings-all?) (map :target) (distinct)) reached)
     :outside-names outside-names}))

(defn- finish-node [{:keys [id] :as node} {:keys [incoming outgoing inbound nodes-by-id]}]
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
        (merge (if (= :clojure (:language node))
                 (names-required (:requirements node))
                 (names-imported (:requirements node) nodes-by-id)))
        (update :definitions #(mapv count-uses %))
        (dissoc :references :local-references :unresolved :requirements :resolved-references))))

(defn build-graph
  "{:nodes {id node} :edges [edge]} from every file's facts."
  [file-facts]
  (let [nodes-by-id (into {}
                          (map (fn [[id facts-list]] [id (merge-files id facts-list)]))
                          (group-by node-id file-facts))
        names-by-id (update-vals nodes-by-id defined-names)
        resolved-by-id (update-vals nodes-by-id #(resolve-references % nodes-by-id names-by-id))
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
