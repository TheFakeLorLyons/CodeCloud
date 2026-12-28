(ns codecloud.languages.python.resolve
  "Where Python's imports lead."
  (:require [clojure.string :as string]
            [codecloud.model.source :refer [directory-of first-present joined]]))

(defn- project-roots
  "The cloud's root, src, lib, and each project's folder with its src."
  [paths manifests]
  (let [project-directories (into (sorted-set)
                                  (comp (filter #(re-find #"(?:^|/)(?:pyproject\.toml|setup\.cfg|setup\.py)$" %))
                                        (map directory-of))
                                  (concat paths (map :path manifests)))]
    (vec (distinct (concat ["" "src" "lib"]
                           (mapcat (fn [directory] [directory (joined directory "src")]) project-directories))))))

(defn- module-path-under
  "A module's file or a package's __init__.py."
  [paths root module-name]
  (let [base (joined root (string/replace module-name "." "/"))]
    (when base
      (first-present paths [(str base ".py") (str base "/__init__.py") (str base ".pyi") (str base "/__init__.pyi")]))))

(defn- searched
  "[roots module]. A relative import starts at its package's folder."
  [{roots :python-roots :as index} path specifier]
  (let [dots (count (re-find #"^\.*" specifier))
        module-name (subs specifier dots)]
    (if (pos? dots)
      [[(nth (iterate directory-of (directory-of path)) (dec dots))] module-name]
      [(distinct (cond->> roots
                   (not (contains? (:paths index) (joined (directory-of path) "__init__.py")))
                   (cons (directory-of path))))
       module-name])))

(defn- import-targets
  "[{:path :names}], each submodule named by a from-import, then the module
  for the other names."
  [{:keys [paths] :as index} path {:keys [specifier names]}]
  (let [[roots module-name] (searched index path specifier)
        module-at (fn [dotted-name]
                    (if (string/blank? dotted-name)
                      (some #(first-present paths [(joined % "__init__.py")]) roots)
                      (some #(module-path-under paths % dotted-name) roots)))
        submodule-name (fn [imported] (if (string/blank? module-name) imported (str module-name "." imported)))
        submodules (into {}
                         (keep (fn [imported]
                                 (when (not= "*" imported)
                                   (when-let [found (module-at (submodule-name imported))]
                                     [imported found]))))
                         names)
        remaining-names (remove #(contains? submodules %) names)
        module-path (when (or (empty? names) (seq remaining-names)) (module-at module-name))]
    (cond-> (mapv (fn [[imported found]] {:path found :names [imported] :module? true}) submodules)
      module-path (conj (cond-> {:path module-path}
                          (seq names) (assoc :names (vec remaining-names)))))))

(def manifests (zipmap ["pyproject.toml" "setup.cfg"] (repeat (constantly {:kind :python-project}))))

(defn index [{:keys [paths manifests]}]
  {:python-roots (project-roots paths manifests)})

(def resolvers
  {:python import-targets
   ;; What python -m runs.
   :python-module (fn [{:keys [paths python-roots]} _path {:keys [specifier]}]
                    (some #(module-path-under paths % specifier) python-roots))})
