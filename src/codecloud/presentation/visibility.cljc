(ns codecloud.presentation.visibility
  "Which pages the filter shows: by named views, folders, files, and languages."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.selection :as selection]
            [codecloud.model.source :as source]
            [codecloud.presentation.page :as page]))

(def no-filter
  {:active-views #{} :only [] :hidden [] :hidden-languages #{}})

(defn filtering? [{:keys [active-views only hidden hidden-languages]}]
  (boolean (or (seq active-views) (seq only) (seq hidden) (seq hidden-languages))))

(defn- active-selections [named-views active-views]
  (into [] (keep #(get named-views %)) (sort active-views)))

(defn- choices
  "A page must be in one of these. Empty when everything may show."
  [named-views {:keys [active-views only]}]
  (mapv selection/compile-selection
        (cond-> (active-selections named-views active-views)
          (seq only) (conj {:include only}))))

(defn visible-ids
  "A page shows when any of its files does and its language isn't hidden."
  [snapshot named-views {:keys [hidden hidden-languages] :as filter-state}]
  (let [compiled-choices (choices named-views filter-state)
        hidden-matcher (when (seq hidden) (selection/compile-selection {:include hidden}))
        hidden-language? (set hidden-languages)
        shown-path? (fn [path]
                      (and (or (empty? compiled-choices)
                               (some #(selection/selected? % path) compiled-choices))
                           (not (and hidden-matcher (selection/selected? hidden-matcher path)))))]
    (into #{}
          (comp (filter (fn [[_id node]]
                          (and (not (hidden-language? (page/language-of node)))
                               (some (comp shown-path? :path) (:files node)))))
                (map key))
          (:namespaces snapshot))))

(defn show-only [patterns]
  (assoc no-filter :only (vec (distinct patterns))))

(defn hide [filter-state patterns]
  (update filter-state :hidden #(vec (distinct (concat % patterns)))))

(defn toggle-view [filter-state view-label]
  (update filter-state :active-views
          #(let [active (set %)]
             (if (contains? active view-label) (disj active view-label) (conj active view-label)))))

(defn- namespace-patterns [snapshot namespace-id]
  (mapv (comp selection/file-pattern :path) (get-in snapshot [:namespaces namespace-id :files])))

(defn neighborhood-patterns
  "A page with what it requires and what requires it."
  [snapshot namespace-id]
  (let [node (get-in snapshot [:namespaces namespace-id])]
    (vec (distinct (mapcat #(namespace-patterns snapshot %)
                           (cons namespace-id (concat (:requires node) (:required-by node))))))))

;; Showing and hiding pages, folders, and languages

(defn- inside? [path directory]
  (or (= "" directory) (string/starts-with? path (str directory "/"))))

(defn- pattern-path
  "{:path :folder?}, nil for a pattern that isn't a plain path."
  [pattern]
  (cond
    (= "/**" pattern) {:path "" :folder? true}
    (or (not (string/starts-with? pattern "/")) (re-find #"[*?\[]" pattern)) nil
    (string/ends-with? pattern "/") {:path (subs pattern 1 (dec (count pattern))) :folder? true}
    :else {:path (subs pattern 1) :folder? false}))

(defn- page-paths [snapshot ids]
  (into [] (comp (mapcat #(get-in snapshot [:namespaces % :files])) (map :path)) ids))

(defn pages-under [snapshot directory]
  (into #{}
        (comp (filter (fn [[_id node]]
                        (let [folder (page/directory node)]
                          (or (= folder directory) (inside? folder directory)))))
              (map key))
        (:namespaces snapshot)))

(defn pages-in-language [snapshot language-id]
  (into #{}
        (comp (filter (fn [[_id node]] (= language-id (page/language-of node))))
              (map key))
        (:namespaces snapshot)))

(defn hide-pages [filter-state snapshot ids]
  (hide filter-state (mapv selection/file-pattern (page-paths snapshot ids))))

(defn hide-folder [filter-state directory]
  (-> filter-state
      (update :hidden (fn [hidden]
                        (vec (remove (fn [pattern]
                                       (when-let [{:keys [path]} (pattern-path pattern)]
                                         (and (not= "" path) (inside? path directory))))
                                     hidden))))
      (hide [(selection/directory-pattern directory)])))

(defn hide-language [filter-state language-id]
  (update filter-state :hidden-languages #(conj (set %) language-id)))

(defn- split-folder
  "Patterns hiding all of `directory` but `kept-paths`."
  [directory kept-paths paths]
  (let [prefix (if (= "" directory) "" (str directory "/"))
        children (group-by (fn [path]
                             (let [rest-of-path (subs path (count prefix))
                                   slash-index (string/index-of rest-of-path "/")]
                               (if slash-index
                                 [:folder (str prefix (subs rest-of-path 0 slash-index))]
                                 [:file path])))
                           (filter #(inside? % directory) paths))]
    (into []
          (mapcat (fn [[[kind child-path] child-paths]]
                    (cond
                      (= :file kind) (when-not (contains? kept-paths child-path)
                                       [(selection/file-pattern child-path)])
                      (some kept-paths child-paths) (split-folder child-path kept-paths paths)
                      :else [(selection/directory-pattern child-path)])))
          (sort-by key children))))

(defn- spared-patterns
  "What hidden `pattern` becomes once `kept-paths` must show."
  [pattern kept-paths paths]
  (let [matcher (selection/compile-selection {:include [pattern]})
        matched (filterv #(selection/selected? matcher %) paths)
        {:keys [path folder?]} (pattern-path pattern)]
    (cond
      (not-any? kept-paths matched) [pattern]
      folder? (split-folder path kept-paths paths)
      :else (into [] (comp (remove kept-paths) (map selection/file-pattern)) matched))))

(defn reveal
  "Changes as little as it can."
  [filter-state snapshot named-views ids]
  (let [target-ids (set ids)
        kept-paths (set (page-paths snapshot target-ids))
        paths (page-paths snapshot (keys (:namespaces snapshot)))
        hidden-language? (set (:hidden-languages filter-state))
        revealed-languages (into #{}
                                 (comp (map #(page/language-of (get-in snapshot [:namespaces %])))
                                       (filter hidden-language?))
                                 target-ids)
        language-siblings (into []
                                (comp (mapcat #(pages-in-language snapshot %))
                                      (remove target-ids))
                                (sort revealed-languages))
        spared (-> filter-state
                   (update :hidden-languages #(reduce disj (set %) revealed-languages))
                   (hide-pages snapshot (sort language-siblings))
                   (update :hidden (fn [hidden]
                                     (vec (distinct (mapcat #(spared-patterns % kept-paths paths) hidden))))))
        compiled-choices (choices named-views spared)
        outside (when (seq compiled-choices)
                  (remove (fn [id]
                            (some (fn [path] (some #(selection/selected? % path) compiled-choices))
                                  (page-paths snapshot [id])))
                          (sort target-ids)))]
    (cond-> spared
      (seq outside) (update :only #(vec (distinct (concat % (map selection/file-pattern
                                                                (page-paths snapshot outside)))))))))

(defn shown-share
  ":all, :none, or :some."
  [shown-ids ids]
  (let [shown-count (count (filter shown-ids ids))]
    (cond
      (zero? shown-count) :none
      (= shown-count (count ids)) :all
      :else :some)))

(defn toggle-pages
  "Hides them when all show, else shows them all."
  [filter-state snapshot named-views shown-ids ids]
  (if (every? shown-ids ids)
    (hide-pages filter-state snapshot (sort ids))
    (reveal filter-state snapshot named-views ids)))

(defn toggle-folder [filter-state snapshot named-views shown-ids directory]
  (let [ids (pages-under snapshot directory)]
    (if (and (seq ids) (every? shown-ids ids))
      (hide-folder filter-state directory)
      (reveal filter-state snapshot named-views ids))))

(defn toggle-language [filter-state snapshot named-views shown-ids language-id]
  (let [ids (pages-in-language snapshot language-id)]
    (if (and (seq ids) (every? shown-ids ids))
      (hide-language filter-state language-id)
      (reveal filter-state snapshot named-views ids))))

(defn folder-tree
  "Nested {:path :page-ids :all-ids :folders}, :all-ids at any depth."
  [snapshot]
  (let [by-directory (group-by #(page/directory (val %)) (:namespaces snapshot))
        with-ancestors (fn [directory]
                         (let [segments (string/split directory #"/")]
                           (map #(string/join "/" (take % segments)) (range 1 (inc (count segments))))))
        directories (into #{""} (mapcat with-ancestors) (remove #{""} (keys by-directory)))
        children-of (group-by source/directory-of (disj directories ""))
        build (fn build [directory]
                (let [folders (mapv build (sort (get children-of directory)))
                      page-ids (vec (sort (map key (get by-directory directory))))]
                  {:path directory
                   :page-ids page-ids
                   :all-ids (into (set page-ids) (mapcat :all-ids) folders)
                   :folders folders}))]
    (build "")))

;; Views

(defn as-selection
  "For saving as a named view. Hidden languages become their pages' files."
  [named-views {:keys [active-views only hidden hidden-languages]} snapshot]
  (let [selections (active-selections named-views active-views)
        everything? (some #(empty? (:include %)) selections)
        language-paths (page-paths snapshot (sort (mapcat #(pages-in-language snapshot %) hidden-languages)))]
    {:include (if everything? [] (vec (distinct (concat (mapcat :include selections) only))))
     :ignore (vec (distinct (concat (mapcat :ignore selections) hidden (map selection/file-pattern language-paths))))}))

(defn- pattern-label [pattern]
  (if (= "/**" pattern)
    "everything"
    (-> pattern
        (string/replace #"^/" "")
        (string/replace #"/$" ""))))

(defn- shortened [labels most]
  (if (> (count labels) most)
    (conj (vec (take most labels)) (str (- (count labels) most) " more"))
    labels))

(defn describe [{:keys [active-views only hidden hidden-languages] :as filter-state}]
  (when (filtering? filter-state)
    (let [most-named 3
          view-phrase (when (seq active-views)
                        (str "the " (collections/spoken-list (sort active-views))
                             (if (= 1 (count active-views)) " view" " views")))
          shown (cond-> []
                  view-phrase (conj view-phrase)
                  (seq only) (into (shortened (map pattern-label only) most-named)))
          hidden-labels (shortened (concat (sort (map (comp :label catalog/language) hidden-languages))
                                           (map pattern-label hidden))
                                   most-named)]
      (string/join " " (cond-> []
                         (seq shown) (conj (str "Showing " (collections/spoken-list shown) "."))
                         (seq hidden-labels) (conj (str "Hiding " (collections/spoken-list hidden-labels) ".")))))))
