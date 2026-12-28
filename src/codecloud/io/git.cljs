(ns codecloud.io.git
  "The git command line. Paths are relative to the cloud's root."
  (:require [clojure.string :as string]
            [codecloud.io.process :as process]
            [codecloud.io.task :as task]))

(defn- run-git [git-executable directory arguments & {:as options}]
  (task/then (process/run git-executable arguments (assoc options :directory directory))
             (fn [{:keys [exit-code stdout stderr]}]
               (if (zero? exit-code)
                 stdout
                 (task/rejected (js/Error. (str "git " (first arguments) " failed: "
                                                (string/trim stderr))))))))

(defn repository-root
  "Promise of the top-level directory, nil outside a repository or without git."
  [git-executable directory]
  (-> (run-git git-executable directory ["rev-parse" "--show-toplevel"])
      (task/then string/trim)
      (task/recover (fn [_error] nil))))

(defn- split-null-separated [output]
  (into [] (remove string/blank?) (string/split output #"\u0000")))

(defn working-tree-files [git-executable directory]
  (task/then (run-git git-executable directory
                      ["-c" "core.quotePath=false" "ls-files" "-z" "--cached" "--others" "--exclude-standard"])
             (fn [output] (vec (distinct (split-null-separated output))))))

(defn ignored-files
  "A folder ignored whole is one entry ending in a slash."
  [git-executable directory]
  (task/then (run-git git-executable directory
                      ["-c" "core.quotePath=false" "ls-files" "-z" "--others" "--ignored" "--exclude-standard"
                       "--directory" "--no-empty-directory"])
             (fn [output] (vec (distinct (split-null-separated output))))))

(defn- committed-blobs
  "{path blob} from `git diff --raw -z`. A record is a header, then one
  path, or two for a rename."
  [output]
  (loop [remaining (seq (split-null-separated output))
         blobs {}]
    (if-let [header (first remaining)]
      (let [[_old-mode _new-mode old-object _new-object status] (string/split header #" ")
            renamed? (contains? #{"R" "C"} (subs status 0 1))
            paths-named (if renamed? 2 1)]
        (recur (drop (inc paths-named) remaining)
               (assoc blobs
                      (nth remaining paths-named)
                      (when-not (re-matches #"0+" old-object) old-object))))
      blobs)))

(defn uncommitted-files
  "Promise of {path blob} for files that differ from the last commit, nil
  for one it lacks. {} before the first commit."
  [git-executable directory]
  (let [;; Reading in the background must not take the index lock from the
        ;; viewer's own git commands.
        background-options ["--no-optional-locks" "-c" "core.quotePath=false"]]
    (-> (task/all [(run-git git-executable directory
                            (into background-options ["diff" "--raw" "-z" "--no-abbrev" "--relative" "-M" "HEAD" "--"]))
                   (run-git git-executable directory
                            (into background-options ["ls-files" "-z" "--others" "--exclude-standard"]))])
        (task/then (fn [[diff-output untracked-output]]
                     (merge (zipmap (split-null-separated untracked-output) (repeat nil))
                            (committed-blobs diff-output))))
        (task/recover (fn [_error] {})))))

(def ^:private field-separator "\u001f")
(def ^:private record-separator "\u001e")

(defn- parse-commit-record [record]
  (let [[sha seconds author subject] (string/split (string/trim record) (re-pattern field-separator))
        object-name-lengths #{40 64}] ; hex digits in SHA-1 and SHA-256 object names
    (when (and sha (contains? object-name-lengths (count sha)))
      {:sha sha
       :time (* 1000 (js/parseInt seconds 10))
       :author author
       :subject subject})))

(defn commits
  "Newest first, as {:sha :time :author :subject}."
  [git-executable directory {:keys [limit extensions]}]
  (task/then (run-git git-executable directory
                      (into ["log" (str "--max-count=" limit)
                             (str "--format=%H" field-separator "%ct" field-separator
                                  "%an" field-separator "%s" record-separator)
                             "--"]
                            (map #(str "*." %))
                            extensions))
             (fn [output]
               (into [] (keep parse-commit-record) (string/split output (re-pattern record-separator))))))

(defn- parse-tree-entry [entry]
  (let [tab-index (string/index-of entry "\t")]
    (when tab-index
      (let [[_mode object-type object-id] (string/split (subs entry 0 tab-index) #" ")]
        (when (= "blob" object-type)
          {:path (subs entry (inc tab-index))
           :blob object-id})))))

(defn tree-files ([git-executable directory sha] (tree-files git-executable directory sha []))
  ([git-executable directory sha paths]
   (task/then (run-git git-executable directory (into ["-c" "core.quotePath=false" "ls-tree" "-r" "-z" sha "--"] paths))
              (fn [output] (into [] (keep parse-tree-entry) (split-null-separated output))))))

(defn- parse-batch-output
  "Sizes in `git cat-file --batch` are in bytes, so this works on the raw buffer."
  [^js buffer]
  (let [newline-byte 10]
    (loop [position 0
           texts (transient {})]
      (let [header-end (.indexOf buffer newline-byte position)]
        (if (neg? header-end)
          (persistent! texts)
          (let [[object-id object-type size-text] (string/split (.toString buffer "utf8" position header-end) #" ")
                content-start (inc header-end)]
            (if (or (= "missing" object-type) (nil? size-text))
              (recur content-start texts)
              (let [content-end (+ content-start (js/parseInt size-text 10))]
                (recur (inc content-end)
                       (assoc! texts object-id (.toString buffer "utf8" content-start content-end)))))))))))

(defn read-blobs
  "Promise of {blob-id text}, from one git process."
  [git-executable directory blob-ids]
  (if (empty? blob-ids)
    (task/resolved {})
    (task/then (run-git git-executable directory ["cat-file" "--batch"]
                        :input (str (string/join "\n" blob-ids) "\n")
                        :binary? true)
               parse-batch-output)))
