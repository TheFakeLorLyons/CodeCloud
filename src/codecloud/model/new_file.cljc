(ns codecloud.model.new-file
  "What a file made from the cloud starts as."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private namespace-extensions #{"clj" "cljs" "cljc"})

(defn name-problem
  "Why `typed` can't be a new file's path, or nil."
  [typed]
  (let [path (string/trim (str typed))]
    (cond
      (string/blank? path) "Name the file."
      (or (re-find #"^(?:[/\\]|[A-Za-z]:)" path)
          (some #{".."} (string/split path #"[/\\]"))) "Give a path inside the cloud's folder."
      (re-find #"[/\\]$" path) "End the path with the file's name.")))

(defn- without-extension [path]
  (string/replace path #"\.[^./]+$" ""))

(defn- namespace-path [namespace-name]
  (-> namespace-name (string/replace "-" "_") (string/replace "." "/")))

(defn source-roots
  "The folders the Clojure namespaces sit below, the deepest first."
  [snapshot]
  (->> (for [[_ {namespace-name :name :keys [files]}] (:namespaces snapshot)
             {:keys [path]} files
             :when (and namespace-name (contains? namespace-extensions (source/file-extension path)))
             :let [stem (without-extension path)
                   tail (namespace-path namespace-name)]
             :when (string/ends-with? stem tail)
             :let [root (subs stem 0 (- (count stem) (count tail)))]
             :when (or (= "" root) (string/ends-with? root "/"))]
         root)
       distinct
       (sort-by count >)))

(defn namespace-name [snapshot path]
  (let [stem (without-extension path)
        root (or (some #(when (string/starts-with? stem %) %) (source-roots snapshot))
                 (re-find #"^(?:src|test|dev)/" stem)
                 "")]
    (-> (subs stem (count root))
        (string/replace "/" ".")
        (string/replace "_" "-"))))

(defn starting-text
  "[text line column], zero-based. A Clojure file starts with its ns form."
  [snapshot path]
  (if (contains? namespace-extensions (source/file-extension path))
    [(str "(ns " (namespace-name snapshot path) ")\n\n\n") 2 0]
    ["" 0 0]))
