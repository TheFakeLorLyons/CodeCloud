(ns codecloud.harness.codebase
  "The codebase that the harness shows, from a bundle, as it is and as
  the browser has changed it."
  (:require [cljs.reader :as reader]
            [clojure.string :as string]
            [codecloud.harness.common :as common]
            [codecloud.model.ignored :as ignored]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.metrics :as metrics]
            [codecloud.model.snapshot-difference :as snapshot-difference]
            [codecloud.model.source :as source]
            [codecloud.presentation.file-texts :as file-texts]))

(defn load-bundle []
  (let [data-name (or (common/query-parameter "data") "orchard")]
    (-> (js/fetch (str "data/" data-name ".edn"))
        (.then (fn [^js response] (.text response)))
        (.then reader/read-string))))

(defonce made-files
  (atom {}))

(def ^:private ignored-stand-in
  "By folder."
  {"" [{:path ".cpcache/" :folder? true :reason :cloud}
       {:path "target/" :folder? true :reason :git}
       {:path ".gitignore" :folder? false :reason :type}
       {:path "notes.md" :folder? false :reason :type}]
   "target/" [{:path "target/classes/" :folder? true}
              {:path "target/generated.clj" :folder? false}]})

(def ^:private generated-text
  "(ns orchard.generated)\n\n(defn built\n  \"Made by the build, so git ignores it.\"\n  []\n  :at-build-time)\n")

(defn- generated-node
  "target/generated.clj, which git ignores."
  []
  (let [lines (string/split-lines generated-text)
        node {:definitions [{:name "built" :kind :function :private? false :line 3 :end-line 6
                             :path "target/generated.clj" :inbound-count 0 :local-count 0}]
              :parse-error? false :name "orchard.generated" :cycle-id nil :external-requires [] :hotspots []
              :requires [] :id "orchard.generated" :kind :namespace :namespace "orchard.generated" :required-by [] :ignored? true
              :files [(merge {:path "target/generated.clj" :dialect "clj" :content-key "generated" :parse-error nil :ignored? true}
                             (source/line-measures lines))]
              :line-count (count lines) :method-count 0
              :doc nil :flag-counts {}
              :importance 0.1}]
    (assoc node :metrics (metrics/namespace-metrics node))))

(def ^:private demo-committed-texts
  "For changes=demo."
  {"src/orchard/harvest.clj"
   "(ns orchard.harvest\n  (:require [orchard.util :as util]))\n\n(defn basket [x]\n  (util/round x))\n\n(def picked-by :hand)\n\n(defn season [x]\n  (util/round-to x))\n"
   "src/orchard/core.clj"
   "(ns orchard.core\n  (:require [orchard.util :as util]\n            [orchard.soil :as soil]\n            [orchard.trees :as trees]))\n\n(defn plant [x]\n  (trees/prune (soil/moisture x)))\n\n(defn grow [x]\n  (trees/prune (util/normalize (soil/moisture x))))\n\n(defn tend [x]\n  (trees/prune (util/normalize (soil/moisture x))))\n"
   "src/orchard/util.clj"
   "(ns orchard.util\n  (:require [clojure.string :as str]))\n\n(defn clamp [x]\n  (str/trim (str x)))\n\n(defn squash [x]\n  (str/lower-case (str x)))\n\n(defn normalize [x]\n  (str/trim (str x)))\n\n(defn label [x]\n  (str/trim (str x)))\n\n(defn slug [x]\n  (str/trim (str x)))\n\n(defn ratio [x]\n  (str/trim (str x)))\n\n(defn spread [x]\n  (str/trim (str x)))\n\n(defn jitter [x]\n  (str/trim (str x)))\n\n(defn round-to [x]\n  (str/trim (str x)))\n"})

(defn- demo-changes
  "None without changes=demo."
  [bundle]
  (if (= "demo" (common/query-parameter "changes"))
    (into {}
          (keep (fn [[path committed-text]]
                  (when-let [text (some #(when (= path (:path %)) (:text %)) (apply concat (vals (:sources bundle))))]
                    [path (assoc (line-changes/change-counts (source/split-lines committed-text) (source/split-lines text))
                                 :base-key "demo"
                                 :base-text committed-text)])))
          demo-committed-texts)
    {}))

(defn- generated-shown? []
  ((ignored/shown-predicate (ignored/chosen-paths (common/remembered :shown-ignored))) "target/generated.clj"))

(defn working-snapshot [bundle]
  (cond-> (update (:snapshot bundle) :namespaces merge (update-vals @made-files :node))
    (generated-shown?) (assoc-in [:namespaces "orchard.generated"] (generated-node))
    :always (line-changes/with-uncommitted-changes (demo-changes bundle))))

(def ^:private earlier-texts
  "{path text} of a page that differs in the sample's earlier commits. The
  bundle only holds the working tree's text."
  {"src/orchard/harvest.clj" (string/join "\n" ["(ns orchard.harvest"
                                                "  (:require [orchard.trees :as trees]"
                                                "            [orchard.util :as util]))"
                                                ""
                                                "(defn basket [x]"
                                                "  (util/round-to x))"
                                                ""
                                                "(defn yield [x]"
                                                "  (trees/plant x))"
                                                ""
                                                "(defn season [x]"
                                                "  (util/round-to x))"
                                                ""])})

(defn- source-files
  [bundle namespace-id source-key]
  (let [working-files (or (:files (get @made-files namespace-id))
                          (when (= "orchard.generated" namespace-id) [{:path "target/generated.clj" :text generated-text}])
                          (get-in bundle [:sources namespace-id] []))]
    (if (= source-key (file-texts/source-key (working-snapshot bundle) namespace-id))
      working-files
      (mapv #(assoc % :text (get earlier-texts (:path %) "")) working-files))))

(defonce ^:private held-snapshots (atom {}))

(defn snapshot-later!
  "As a difference when it can be, as the extension sends it."
  [deliver! milliseconds snapshot]
  (js/setTimeout (fn []
                   (let [difference (snapshot-difference/from-held @held-snapshots snapshot)]
                     (swap! held-snapshots snapshot-difference/holding snapshot)
                     (deliver! (if difference
                                 (assoc difference :type :host/snapshot-patch)
                                 {:type :host/snapshot :snapshot snapshot}))))
                 milliseconds))

(defmethod common/answer! :view/select-snapshot [bundle {:keys [snapshot-id whole?]} deliver!]
  (when whole? (reset! held-snapshots {}))
  (snapshot-later! deliver! 120 (if (= :working-tree snapshot-id)
                                  (working-snapshot bundle)
                                  (get-in bundle [:commit-snapshots snapshot-id]))))

(defmethod common/answer! :view/request-sources [bundle {:keys [snapshot-id namespaces]} deliver!]
  (common/later! deliver! 60 {:type :host/sources
                              :snapshot-id snapshot-id
                              :entries (mapv (fn [{:keys [namespace-id source-key]}]
                                               {:namespace-id namespace-id
                                                :source-key source-key
                                                :files (source-files bundle namespace-id source-key)})
                                             namespaces)}))

(defonce edited-texts (atom {}))

(defn bundle-text [bundle path]
  (some #(when (= path (:path %)) (:text %)) (apply concat (vals (:sources bundle)))))

(defn texts-now [bundle paths]
  (into {} (map (fn [path] [path (or (get @edited-texts path) (bundle-text bundle path))])) paths))

(defmethod common/answer! :view/list-ignored [_bundle {folder :path} deliver!]
  (common/later! deliver! 80 {:type :host/ignored :path folder :entries (get ignored-stand-in folder []) :more 0}))
