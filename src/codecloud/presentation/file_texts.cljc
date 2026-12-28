(ns codecloud.presentation.file-texts
  "The text of the cloud's files, as it was read and as it is typed."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]
            [codecloud.presentation.page :as page]))

(defn source-key
  "Stays the same across commits that leave the page's files alone."
  [snapshot namespace-id]
  [namespace-id (mapv :content-key (get-in snapshot [:namespaces namespace-id :files]))])

(defn text-snapshot
  "The snapshot whose text shows. A tour's slide has the code as it is now,
  whatever the cloud shows."
  [{:keys [tour working-snapshot snapshot]}]
  (if tour working-snapshot snapshot))

(defn source-of
  "nil until the text is here. In the snapshot shown, unless given another."
  ([state namespace-id] (source-of state namespace-id (text-snapshot state)))
  ([state namespace-id snapshot] (get (:sources state) (source-key snapshot namespace-id))))

(defn namespace-for-path
  "Ignores case when nothing matches exactly, as on Windows."
  [snapshot path]
  (let [holds? (fn [matches?] (some (fn [[id node]] (when (some #(matches? (:path %)) (:files node)) id))
                                    (:namespaces snapshot)))]
    (or (holds? #(= path %))
        (holds? #(= (string/lower-case path) (string/lower-case %))))))

(defn file-now
  "{:path :namespace-id :node :language :lines} with what is typed, from the
  cloud, or from the host for a file the cloud leaves out. Without :lines
  before the text arrives, and nil for a file that isn't there."
  [{:keys [buffers working-snapshot] :as state} path]
  (let [{:keys [lines language] :as buffer} (get buffers path)
        namespace-id (or (:namespace-id buffer) (namespace-for-path working-snapshot path))
        node (get-in working-snapshot [:namespaces namespace-id])]
    (when (or node buffer)
      {:path path
       :namespace-id namespace-id
       :node node
       :language (if node (page/file-language node path) language)
       :lines (or lines
                  (some #(when (= path (:path %)) (vec (source/split-lines (:text %))))
                        (source-of state namespace-id working-snapshot)))})))

(defn texts-now
  "{path text}, each line ending in \\n, for those whose text is here."
  [state paths]
  (into {}
        (keep (fn [path]
                (when-let [lines (:lines (file-now state path))]
                  [path (str (string/join "\n" lines) "\n")])))
        paths))
