(ns codecloud.languages.c.resolve
  "Where #includes and module imports lead, by the folders build files name."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source :refer [ancestor-directories directory-of first-present joined]]))

;; Include folders in build files are {:folder :base}, the base being
;; :manifest for the build file's folder, :root for the cloud's, or :absolute.

(defn- collapsed
  "Folds . and .. away."
  [path]
  (let [root (re-find #"^(?:/|[A-Za-z]:/)" path)
        segments (reduce (fn [kept segment]
                           (cond
                             (contains? #{"" "."} segment) kept
                             (and (= ".." segment) (seq kept) (not= ".." (peek kept))) (pop kept)
                             :else (conj kept segment)))
                         []
                         (string/split (subs path (count root)) #"/"))]
    (str root (string/join "/" segments))))

(defn- folder-entry
  "{:folder :base}, or :absolute from a file system root."
  [folder base]
  (let [forward (source/forward-slashes folder)]
    (if (re-find #"^(?:/|[A-Za-z]:/)" forward)
      {:folder (collapsed forward) :base :absolute}
      {:folder forward :base base})))

(defn- argument-folders
  "From -I, -iquote, -isystem, -idirafter, and /I."
  [arguments]
  (loop [remaining arguments
         found []]
    (if-let [argument (first remaining)]
      (if-let [[_ joined] (re-matches #"(?:-I|-iquote|-isystem|-idirafter|/I)(.*)" argument)]
        (if (string/blank? joined)
          (recur (drop 2 remaining) (cond-> found (second remaining) (conj (folder-entry (second remaining) :manifest))))
          (recur (rest remaining) (conj found (folder-entry joined :manifest))))
        (recur (rest remaining) found))
      found)))

(defn- json-unescaped
  "Backslashes become path separators."
  [text]
  (-> text
      (string/replace "\\\\" "/")
      (string/replace "\\\"" "\"")))

(defn- compile-commands-folders
  "Read with patterns, since compile_commands.json can run to megabytes."
  [text]
  (distinct
   (for [entry (re-seq #"\{[^{}]*\}" text)
         :let [directory (some-> (re-find #"\"directory\"\s*:\s*\"((?:[^\"\\]|\\.)*)\"" entry) second json-unescaped)]
         [_ written] (re-seq #"(?:^|[\s\"])(?:-I|-iquote|-isystem|-idirafter|/I)(?:\"\s*,\s*\"|\s+)?([^\s\",\[\]]+)" entry)
         :let [folder (folder-entry (json-unescaped written) :manifest)]]
     (if (and directory (not= :absolute (:base folder)))
       (folder-entry (str directory "/" (:folder folder)) :manifest)
       folder))))

(def ^:private cmake-keywords
  "Words CMake's include commands take besides folders."
  #{"SYSTEM" "BEFORE" "AFTER" "PUBLIC" "PRIVATE" "INTERFACE"})

(defn- cmake-folder
  "nil when it needs a variable only CMake knows."
  [argument]
  (let [unwrapped (or (second (re-matches #"\$<BUILD_INTERFACE:(.*)>" argument)) argument)
        [_ variable remainder] (re-matches #"\$\{(CMAKE_CURRENT_SOURCE_DIR|CMAKE_CURRENT_LIST_DIR|PROJECT_SOURCE_DIR|CMAKE_SOURCE_DIR)\}/?(.*)"
                                           unwrapped)]
    (cond
      variable (folder-entry (if (string/blank? remainder) "." remainder)
                             (if (contains? #{"PROJECT_SOURCE_DIR" "CMAKE_SOURCE_DIR"} variable) :root :manifest))
      (string/includes? unwrapped "$") nil
      :else (folder-entry unwrapped :manifest))))

(defn- cmake-include-folders
  "From include_directories and target_include_directories, whose first
  word is the target."
  [text]
  (let [uncommented (string/replace text #"(?m)#.*$" "")]
    (for [[_ command arguments] (re-seq #"(?i)\b(include_directories|target_include_directories)\s*\(([^)]*)\)" uncommented)
          :let [words (map #(string/replace % #"^\"|\"$" "") (re-seq #"\"[^\"]*\"|[^\s\"]+" arguments))
                folders (if (= "target_include_directories" (string/lower-case command)) (rest words) words)]
          folder folders
          :when (not (contains? cmake-keywords (string/upper-case folder)))
          :let [entry (cmake-folder folder)]
          :when entry]
      entry)))

(defn- meson-include-folders [text]
  (for [[_ arguments] (re-seq #"include_directories\s*\(([^)]*)\)" text)
        [_ single-quoted double-quoted] (re-seq #"'([^']*)'|\"([^\"]*)\"" arguments)]
    (folder-entry (or single-quoted double-quoted) :manifest)))

(defn- c-build [folders]
  {:kind :c-build :include-folders (vec (distinct folders))})

(def manifests
  (let [read-makefile (fn [text]
                        (c-build (remove #(string/includes? (:folder %) "$") (argument-folders (re-seq #"\S+" text)))))]
    {"compile_commands.json" (comp c-build compile-commands-folders)
     "compile_flags.txt" (fn [text] (c-build (argument-folders (remove string/blank? (map string/trim (string/split-lines text))))))
     "CMakeLists.txt" (comp c-build cmake-include-folders)
     "Makefile" read-makefile
     "makefile" read-makefile
     "GNUmakefile" read-makefile
     "meson.build" (comp c-build meson-include-folders)}))

;; Imports

(defn- absolute-folder-in-cloud
  "By the longest run of its last folders, so a build file from another
  machine still fits."
  [folders absolute]
  (let [segments (remove string/blank? (string/split absolute #"/"))]
    (some (fn [dropped]
            (let [candidate (string/join "/" (drop dropped segments))]
              (when (contains? folders candidate) candidate)))
          (range (count segments)))))

(defn- include-folders
  "The cloud file's :include-paths first, then those of build files."
  [paths manifests include-paths]
  (let [folders (into #{} (mapcat ancestor-directories) paths)
        from-manifests (for [{:keys [path manifest]} manifests
                             :when (= :c-build (:kind manifest))
                             {:keys [folder base]} (:include-folders manifest)]
                         (case base
                           :absolute (absolute-folder-in-cloud folders folder)
                           :root (joined "" folder)
                           (joined (directory-of path) folder)))]
    (vec (distinct (filter #(contains? folders %)
                           (concat (map #(joined "" %) include-paths) from-manifests))))))

(defn- shared-folder-count [path other]
  (count (take-while true? (map = (string/split (directory-of path) #"/") (string/split (directory-of other) #"/")))))

(defn- nearest-ending
  "The file whose path ends with `specifier`. Of several, the one nearest
  `path`, or nil on a tie."
  [paths-by-file-name path specifier]
  (let [tail (string/replace specifier #"^(?:\.{1,2}/)+" "")
        candidates (filter #(or (= % tail) (string/ends-with? % (str "/" tail)))
                           (get paths-by-file-name (source/file-name tail)))]
    (if (<= (count candidates) 1)
      (first candidates)
      (let [[best runner-up] (sort-by (comp - first) (map (juxt #(shared-folder-count path %) identity) candidates))]
        (when (> (first best) (first runner-up)) (second best))))))

(defn- include-target
  "Beside the including file for a quoted name, then in the include
  folders, then by the end of the path."
  [{:keys [paths paths-by-file-name] folders :include-folders} path {:keys [specifier system?]}]
  (or (when-not system? (first-present paths [(joined (directory-of path) specifier)]))
      (first-present paths (map #(joined % specifier) folders))
      (nearest-ending paths-by-file-name path specifier)))

(defn- module-paths
  "{name path}, a partition as shapes:circles."
  [file-facts]
  (into {}
        (keep (fn [{:keys [path module]}]
                (let [{module-name :name :keys [export?] module-partition :partition} module]
                  (cond
                    module-partition [(str module-name ":" module-partition) path]
                    export? [module-name path]))))
        file-facts))

(defn index [{:keys [file-facts paths manifests include-paths]}]
  {:include-folders (include-folders paths manifests include-paths)
   :paths-by-file-name (group-by source/file-name paths)
   :module-paths (module-paths file-facts)})

(def resolvers
  {:c-include include-target
   :cpp-module (fn [{:keys [module-paths]} _path {:keys [specifier]}] (get module-paths specifier))})
