(ns codecloud.io.files
  "File access for the analyzer, which reads text, hashes it as git does,
  walks folders outside git, and lists what ignored folders hold."
  (:require ["crypto" :as crypto]
            ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.io.task :as task]
            [codecloud.languages.json :as json]
            [codecloud.model.ignore :as ignore]))

(defn absolute-path
  "Joins a root directory and a relative path that uses forward slashes,
  producing a path in the platform's own form."
  [root-directory relative]
  (apply path/join root-directory (string/split relative #"/")))

(defn read-text
  "Resolves to the UTF-8 contents of a file, or nil when it cannot be read
  (deleted, a directory, or not permitted)."
  [file-path]
  (-> (.readFile (.-promises fs) file-path "utf8")
      (task/recover (fn [_error] nil))))

(defn read-json-file
  "Resolves to the data of a JSON file, read with comments and trailing
  commas as editor settings files hold them, or nil when it cannot be
  read as JSON."
  [file-path]
  (task/then (read-text file-path)
             (fn [text]
               (when text
                 (try
                   (js->clj (js/JSON.parse text))
                   (catch :default _error
                     (json/read-json text)))))))

(defn write-text
  "Writes UTF-8 text to a file, creating parent directories."
  [file-path text]
  (-> (.mkdir (.-promises fs) (path/dirname file-path) #js {:recursive true})
      (task/then (fn [_] (.writeFile (.-promises fs) file-path text "utf8")))))

(defn relative-path
  "`file-path` relative to `root` with forward slashes, as the view names
  files, or as it is when it lies outside `root`."
  [root file-path]
  (let [relative (path/relative root file-path)]
    (if (or (string/starts-with? relative "..") (path/isAbsolute relative))
      file-path
      (string/replace relative "\\" "/"))))

(defn path-exists? [file-path]
  (.existsSync fs file-path))

(defn content-key
  "The git blob id of `text`, so a file on disk shares cache entries with
  the same blob from history."
  [text]
  (let [^js content (js/Buffer.from text "utf8")]
    (-> (.createHash crypto "sha1")
        (.update (str "blob " (.-length content) "\u0000"))
        (.update content)
        (.digest "hex"))))

(defn stamp
  "Resolves to what changes with a file's content, its times, size, and
  inode, or nil when it is not a readable file."
  [file-path]
  (-> (.stat (.-promises fs) file-path)
      (task/then (fn [^js stats]
                   (when (.isFile stats)
                     [(.-mtimeMs stats) (.-ctimeMs stats) (.-size stats) (.-ino stats)])))
      (task/recover (fn [_error] nil))))

(defn- directory-entries [directory]
  (-> (.readdir (.-promises fs) directory #js {:withFileTypes true})
      (task/then (fn [entries] (vec entries)))
      (task/recover (fn [_error] []))))

(defn- relative-child [relative-directory ^js entry]
  (if (= "" relative-directory)
    (.-name entry)
    (str relative-directory "/" (.-name entry))))

(defn- sorted-entries
  "{:subdirectories :files :ignored-subdirectories :ignored-files} of a
  directory's entries as relative paths, by whether the ignore rules keep
  them."
  [entries relative-directory rule-sets]
  (let [{subdirectories true ignored-subdirectories false}
        (group-by #(not (ignore/directory-ignored? rule-sets %))
                  (into [] (comp (filter #(.isDirectory ^js %)) (map #(relative-child relative-directory %))) entries))
        {files true ignored-files false}
        (group-by #(not (ignore/ignored? rule-sets %))
                  (into [] (comp (filter #(.isFile ^js %)) (map #(relative-child relative-directory %))) entries))]
    {:subdirectories (vec subdirectories)
     :files (vec files)
     :ignored-subdirectories (vec ignored-subdirectories)
     :ignored-files (vec ignored-files)}))

(defn walk-tree
  "Resolves to {:files :ignored-folders :ignored-files} under
  `root-directory`, as each .gitignore and `base-rule-sets` decide, ignored
  folders ending in a slash. For roots outside git."
  [root-directory base-rule-sets]
  (letfn [(walk-directory [relative-directory inherited-rule-sets]
            (let [directory (if (= "" relative-directory)
                              root-directory
                              (absolute-path root-directory relative-directory))
                  parallel-walks 8]
              (-> (task/all [(read-text (path/join directory ".gitignore")) (directory-entries directory)])
                  (task/then
                   (fn [[gitignore-text entries]]
                     (let [rule-sets (cond-> inherited-rule-sets
                                       gitignore-text (conj (ignore/rule-set-from-text relative-directory gitignore-text)))
                           {:keys [subdirectories files ignored-subdirectories ignored-files]}
                           (sorted-entries entries relative-directory rule-sets)]
                       (task/then (task/map-limited parallel-walks #(walk-directory % rule-sets) subdirectories)
                                  (fn [nested]
                                    {:files (into files (mapcat :files) nested)
                                     :ignored-folders (into (mapv #(str % "/") ignored-subdirectories)
                                                            (mapcat :ignored-folders) nested)
                                     :ignored-files (into ignored-files (mapcat :ignored-files) nested)}))))))))]
    (walk-directory "" (vec base-rule-sets))))

(defn walk-files
  "Relative paths under `root-directory` passing `wanted-file?`, honoring
  each .gitignore and `base-rule-sets`. For roots outside git."
  [root-directory base-rule-sets wanted-file?]
  (task/then (walk-tree root-directory base-rule-sets)
             (fn [{:keys [files]}] (filterv wanted-file? files))))

(defn files-under
  "Resolves to the relative paths of every file inside the folder at
  `relative-folder`, however deep and whatever ignores it, leaving out
  .git folders."
  [root-directory relative-folder]
  (letfn [(walk-directory [relative-directory]
            (let [parallel-walks 8]
              (task/then (directory-entries (absolute-path root-directory relative-directory))
                         (fn [entries]
                           (let [folders (into []
                                               (comp (filter #(.isDirectory ^js %))
                                                     (remove #(= ".git" (.-name ^js %)))
                                                     (map #(relative-child relative-directory %)))
                                               entries)
                                 found (into []
                                             (comp (filter #(.isFile ^js %)) (map #(relative-child relative-directory %)))
                                             entries)]
                             (task/then (task/map-limited parallel-walks walk-directory folders)
                                        (fn [nested] (into found cat nested))))))))]
    (walk-directory relative-folder)))

(defn folder-children
  "Resolves to what the folder at `relative-folder` directly holds, as
  [{:name :folder?}], \"\" standing for `root-directory` itself."
  [root-directory relative-folder]
  (task/then (directory-entries (if (= "" relative-folder) root-directory (absolute-path root-directory relative-folder)))
             (fn [entries]
               (into []
                     (keep (fn [^js entry]
                             (cond
                               (.isDirectory entry) {:name (.-name entry) :folder? true}
                               (.isFile entry) {:name (.-name entry) :folder? false})))
                     entries))))
