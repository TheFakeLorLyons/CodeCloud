(ns codecloud.languages.r.link
  "Finds the R files that use one another's names without a source(): a
  package's, its tests, and a Shiny app's."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(defn- scopes-of
  "{:shares-in :sees}, nearest first. A package's files share theirs, its
  tests see them and their helpers, and a Shiny app sees global.R and its R
  folder."
  [path {:keys [package-folders app-folders]}]
  (let [folder (source/directory-of path)
        file-name (string/lower-case (source/file-name path))
        project (when (= "R" (source/file-name folder)) (source/directory-of folder))
        tested (some #(when (= "tests" (source/file-name %)) (source/directory-of %))
                     (take-while (complement string/blank?) (iterate source/directory-of folder)))
        package-files? (contains? package-folders project)
        app-scripts? (contains? app-folders project)
        test-files? (contains? package-folders tested)
        in-app? (contains? app-folders folder)]
    {:shares-in (cond-> []
                  package-files? (conj [:package project])
                  app-scripts? (conj [:app project])
                  (and test-files? (re-find #"^(?:helper|setup)" file-name)) (conj [:tests folder])
                  (and in-app? (= "global.r" file-name)) (conj [:app folder]))
     :sees (cond-> []
             package-files? (conj [:package project])
             app-scripts? (conj [:app project])
             test-files? (conj [:tests folder] [:package tested])
             in-app? (conj [:app folder]))}))

(defn- with-packages-found
  "An attached package is seen whole. One named with :: gives the names
  written with it."
  [{:keys [imports] :as facts} folder-of]
  (let [here? #(and (= :shared-names (:resolver %)) (contains? folder-of (:specifier %)))
        scope-of #(vector :package (get folder-of (:specifier %)))]
    (-> facts
        (update :sees into (comp (filter here?) (remove :qualified?) (map scope-of)) imports)
        (assoc :imports (into []
                              (comp (remove #(and (here? %) (not (:qualified? %))))
                                    (map #(cond-> % (here? %) (assoc :scope (scope-of %) :drop-unresolved? true))))
                              imports)))))

(defn with-scopes
  "Adds the scopes, given which folders the manifests say are packages."
  [file-facts manifests _settings]
  (let [folder-of (into {}
                        (keep (fn [{:keys [path manifest]}]
                                (when (and (= :r-package (:kind manifest)) (:name manifest))
                                  [(:name manifest) (source/directory-of path)])))
                        manifests)
        projects {:package-folders (set (vals folder-of))
                  :app-folders (into #{}
                                     (comp (map :path)
                                           (filter #(re-find #"(?i)(?:^|/)(?:app|server|ui)\.r$" %))
                                           (map source/directory-of))
                                     file-facts)}]
    (mapv (fn [{:keys [path] :as facts}] (with-packages-found (merge facts (scopes-of path projects)) folder-of))
          file-facts)))
