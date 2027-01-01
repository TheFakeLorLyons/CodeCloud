(ns codecloud.languages.links
  "For a :link that follows the names files write to the files that define
  them. What one file's names lead to is gathered as {:lines {path line}
  :outside {name line} :own {definition-name uses} :own-binds #{bind}
  :claimed #{local}}."
  (:require [codecloud.steps :as steps]))

(def nothing-found {:lines {} :outside {} :own {} :own-binds #{} :claimed #{}})

(defn with-line
  "The first to bind a name keeps it."
  [{:keys [claimed lines] :as gathered} reached {:keys [written line binds uses all?]}]
  (let [unclaimed (into [] (remove #(contains? claimed (:local %))) binds)
        known (or (get lines reached) {:specifier written :line line :binds [] :uses {} :all? false})]
    ;; Runs for every name of every file at each change.
    (assoc gathered
           :claimed (into claimed (map :local) unclaimed)
           :lines (assoc lines reached (cond-> known
                                         (seq unclaimed) (update :binds into unclaimed)
                                         uses (update :uses #(merge-with + % uses))
                                         all? (assoc :all? true))))))

(defn with-use
  "Counts uses of a definition here or in another file. A name that isn't
  the definition's own still leads there."
  [gathered path [defining defined] use-count {:keys [binds] :as written-at}]
  (if (= path defining)
    (-> gathered
        (update-in [:own defined] (fnil + 0) use-count)
        (update :own-binds into (remove #(= defined (:local %))) binds))
    (with-line gathered defining (assoc written-at :uses {defined use-count}))))

(defn with-outside
  "`locals` are the names that stand for something outside the cloud."
  [gathered outside-name line locals]
  (update-in gathered [:outside outside-name]
             (fn [known] (update (or known {:line line :locals #{}}) :locals into locals))))

(defn- with-imports [{:keys [path] :as facts} {:keys [lines outside own own-binds]}]
  (let [import-of (fn [specifier line binds] {:specifier specifier :kind :import :resolver :known-file :line line :binds binds})]
    (assoc facts
           :local-references own
           :imports (into (vec (for [[reached {:keys [specifier line binds uses all?]}] (sort-by (juxt (comp :line val) key) lines)]
                                 (cond-> (import-of specifier line (cond-> binds (seq uses) (conj {:local nil :name nil :uses uses})))
                                   true (assoc :file reached)
                                   all? (assoc :brings-all? true))))
                          (concat (for [[specifier {:keys [line locals]}] (sort-by key outside)]
                                    (import-of specifier line (mapv (fn [local] {:local local}) (sort locals))))
                                  (when (seq own-binds)
                                    [(assoc (import-of path 1 (vec (sort-by :local own-binds))) :file path :own-names? true)]))))))

(defn keeping
  "A :link that leads each file by what all of them say together. Most
  changes are to one file, so it keeps what no other file's names could see
  change:

  :seen-by-others  (fn [facts]) giving what other files' names can depend on
  :project         (fn [file-facts manifests settings]) giving what all
                   files say together
  :lead            (fn [project facts]) giving a file's facts"
  [{:keys [seen-by-others project lead]}]
  (let [last-led (atom nil)
        follow (fn [before files manifests settings]
                 (let [by-path (into {} (map (juxt :path vector)) files)
                       outlined (steps/each (:outlined before) [seen-by-others] by-path)
                       seen [(steps/results outlined) manifests settings]
                       together (if (= seen (:seen before)) (:together before) (project files manifests settings))]
                   {:outlined outlined
                    :seen seen
                    :together together
                    :led (steps/each (:led before) [lead together] by-path)}))]
    (fn [file-facts manifests settings]
      (vals (steps/results (:led (swap! last-led follow file-facts manifests settings)))))))

(defn following
  "A :link that adds the :imports and :local-references of files carrying
  `written-fact`, which it takes away. :gather is (fn [project facts])
  giving what a file's names lead to, and the rest as in `keeping`."
  [{:keys [written-fact gather] :as how}]
  (let [link (keeping (assoc how :lead (fn [together facts]
                                         (with-imports (dissoc facts written-fact) (gather together facts)))))]
    (fn [file-facts manifests settings]
      ;; One that could not be read stays as it was.
      (link (filterv written-fact file-facts) manifests settings))))
