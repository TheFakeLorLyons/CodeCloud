(ns codecloud.languages.javascript.resolve
  "Where JavaScript and TypeScript imports lead: relative paths,
  tsconfig.json aliases, and the cloud's own packages."
  (:require [clojure.string :as string]
            [codecloud.languages.json :as json]
            [codecloud.model.source :refer [directory-of first-present joined]]))

(defn- script-configs
  "[{:directory :base :aliases}], deepest first."
  [manifests]
  (->> manifests
       (filter #(= :script-config (get-in % [:manifest :kind])))
       (map (fn [{:keys [path manifest]}]
              (let [directory (directory-of path)
                    base (joined directory (or (:base-url manifest) "."))]
                {:directory directory
                 :base (when (:base-url manifest) base)
                 :aliases (for [[pattern targets] (:paths manifest)
                                :when (and (string? pattern) (sequential? targets))]
                            [pattern (filterv string? targets) (or base directory)])})))
       (sort-by (comp - count :directory))
       vec))

(defn- packages
  "{package-name {:directory :main}}."
  [manifests]
  (into {}
        (keep (fn [{:keys [path manifest]}]
                (when (and (= :package (:kind manifest)) (string? (:name manifest)))
                  [(:name manifest) {:directory (directory-of path) :main (:main manifest)}])))
        manifests))

(def ^:private script-extensions
  [".ts" ".tsx" ".js" ".jsx" ".mjs" ".cjs" ".mts" ".cts" ".d.ts"])

(defn- probe-script
  "Tries extensions, index files, and a .ts file written as .js."
  [paths candidate]
  (when candidate
    (or (first-present paths [candidate])
        (first-present paths (map #(str candidate %) script-extensions))
        (first-present paths (map #(str candidate "/index" %) script-extensions))
        (when-let [[_ stem extension] (re-find #"^(.*)\.(js|jsx|mjs|cjs)$" candidate)]
          (first-present paths (map #(str stem %) (case extension
                                                    "js" [".ts" ".tsx"]
                                                    "jsx" [".tsx"]
                                                    "mjs" [".mts"]
                                                    "cjs" [".cts"])))))))

(defn- alias-match
  "What the * of a pattern such as @/* stands for, or nil."
  [pattern specifier]
  (if-let [star (string/index-of pattern "*")]
    (let [prefix (subs pattern 0 star)
          suffix (subs pattern (inc star))]
      (when (and (string/starts-with? specifier prefix)
                 (string/ends-with? specifier suffix)
                 (>= (count specifier) (+ (count prefix) (count suffix))))
        (subs specifier (count prefix) (- (count specifier) (count suffix)))))
    (when (= pattern specifier) "")))

(defn- bare-script-target [{:keys [paths] package-entries :packages configs :script-configs} path specifier]
  (let [covering (filter #(or (string/blank? (:directory %))
                              (string/starts-with? path (str (:directory %) "/")))
                         configs)]
    (or (some (fn [{:keys [aliases base]}]
                (or (some (fn [[pattern targets alias-base]]
                            (when-let [matched (alias-match pattern specifier)]
                              (some #(probe-script paths (joined alias-base (string/replace % "*" matched))) targets)))
                          aliases)
                    (when base (probe-script paths (joined base specifier)))))
              covering)
        (some (fn [[package-name {:keys [directory main]}]]
                (cond
                  (= specifier package-name)
                  (or (when main (probe-script paths (joined directory main)))
                      (probe-script paths (joined directory "index")))
                  (string/starts-with? specifier (str package-name "/"))
                  (probe-script paths (joined directory (subs specifier (inc (count package-name)))))))
              package-entries))))

(defn- script-target [{:keys [paths] :as index} path specifier]
  (cond
    (or (string/starts-with? specifier "./") (string/starts-with? specifier "../") (= "." specifier) (= ".." specifier))
    (probe-script paths (joined (directory-of path) specifier))
    (string/starts-with? specifier "/") (probe-script paths (joined "" specifier))
    :else (bare-script-target index path specifier)))

(defn- read-package [text]
  (let [package (json/read-json text)]
    {:kind :package
     :name (when (map? package) (get package "name"))
     :main (when (map? package) (or (get package "module") (get package "main")))}))

(defn- read-script-config [text]
  (let [config (json/read-json text)
        options (when (map? config) (get config "compilerOptions"))]
    {:kind :script-config
     :base-url (when (map? options) (get options "baseUrl"))
     :paths (when (map? options) (get options "paths"))}))

(def manifests
  {"package.json" read-package
   "tsconfig.json" read-script-config
   "jsconfig.json" read-script-config})

(defn index [{:keys [manifests]}]
  {:script-configs (script-configs manifests)
   :packages (packages manifests)})

(def resolvers
  {:javascript (fn [index path {:keys [specifier]}] (script-target index path specifier))})
