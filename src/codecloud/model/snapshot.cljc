(ns codecloud.model.snapshot
  "One moment of a codebase: its measured pages, edges, and cycles."
  (:require [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.cycles :as cycles]
            [codecloud.model.graph :as graph]
            [codecloud.model.importance :as importance]
            [codecloud.model.metrics :as metrics]
            [codecloud.model.resolution :as resolution]
            [codecloud.model.restriction :as restriction]
            [codecloud.model.source :as source]
            [codecloud.steps :as steps]))

(defn- shortened-doc [doc]
  (let [longest-doc 600]
    (some-> doc (source/clipped longest-doc))))

(defn- worst-hotspots [hotspots]
  (let [most-listed 12]
    (vec (take most-listed (sort-by (juxt (comp - :score) :path :line) hotspots)))))

(defn- platform-severity
  "Clojure refuses to load a cycle. The catalog says for other languages."
  [platform]
  (if (contains? catalog/clojure-platforms platform) :error (catalog/cycle-severity platform)))

(defn- with-severity [found-cycle]
  (assoc found-cycle :severity (if (some #(= :error (platform-severity %)) (:platforms found-cycle)) :error :warning)))

(defn- with-cycles-marked
  "{:cycles :cycle-of {node-id cycle} :edges}."
  [edges]
  (let [{found-cycles :cycles :keys [cycle-id-of]} (cycles/find-cycles edges)
        cycles (mapv with-severity found-cycles)
        cyclic? (cycles/cyclic-edge-predicate (filterv #(= :error (:severity %)) cycles))
        looped? (cycles/cyclic-edge-predicate (filterv #(= :warning (:severity %)) cycles))]
    {:cycles cycles
     :cycle-of (update-vals cycle-id-of cycles)
     :edges (mapv (fn [edge]
                    (cond-> (assoc edge :cyclic? (cyclic? edge))
                      (looped? edge) (assoc :cycle-warning? true)))
                  edges)}))

(defn- page [{:keys [files] :as node} metrics importance {:keys [id severity]}]
  (-> node
      (assoc :metrics metrics
             :importance importance
             :cycle-id id
             :parse-error? (boolean (some :parse-error files)))
      (cond-> id (assoc :cycle-severity severity))
      (cond-> (and (seq files) (every? :ignored? files)) (assoc :ignored? true))
      (update :doc shortened-doc)
      (update :hotspots worst-hotspots)
      (dissoc :line-count :method-count :inbound-references)))

(defn build
  "{:snapshot} with the steps that led there. `before` is the last build, or
  nil. The snapshot is the same either way, but quicker from one that shares
  most of its files. Manifests guide resolution without becoming pages, and
  so do the cloud file's :include-paths and :main-folder."
  [before all-facts {:keys [id label weights] taken-at :time :as options}]
  (let [manifests (filterv :manifest all-facts)
        settings (select-keys options [:include-paths :main-folder])
        resolved (resolution/resolve-imports (:resolved before)
                                             languages/adapters
                                             (languages/linked (filterv (complement :manifest) all-facts) manifests settings)
                                             manifests
                                             settings)
        {:keys [nodes] :as graph} (graph/build-graph (:graph before) (:file-facts resolved))
        marked (steps/whole (:marked before) [with-cycles-marked (:edges graph)])
        {:keys [cycles cycle-of edges]} (:result marked)
        measured (steps/each (:measured before) [metrics/namespace-metrics] (update-vals nodes vector))
        metrics-by-id (steps/results measured)
        weights (merge importance/default-weights weights)
        importance-of (importance/scores metrics-by-id weights)
        paged (steps/each (:paged before) [page]
                          (into {}
                                (map (fn [[node-id node]]
                                       [node-id [node (get metrics-by-id node-id) (get importance-of node-id 0) (get cycle-of node-id)]]))
                                nodes))
        namespaces (steps/results paged)]
    {:snapshot {:id id
                :label label
                :time taken-at
                :weights weights
                :namespaces namespaces
                :edges edges
                :cycles cycles
                :totals (restriction/totals namespaces cycles edges)}
     :resolved resolved
     :graph graph
     :marked marked
     :measured measured
     :paged paged}))
