(ns codecloud.io.files
  "File access for the analyzer."
  (:require ["crypto" :as crypto]
            ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.io.task :as task]
            [codecloud.languages.json :as json]
            [codecloud.model.ignore :as ignore]
            [codecloud.model.source :as source]))

(defn absolute-path [root-directory relative]
  (apply path/join root-directory (string/split relative #"/")))

(defn read-text
  "Promise of the text, or nil when it can't be read."
  [file-path]
  (-> (.readFile (.-promises fs) file-path "utf8")
      (task/recover (fn [_error] nil))))

(defn read-json-file
  "Allows comments and trailing commas, as VS Code's settings do."
  [file-path]
  (task/then (read-text file-path)
             (fn [text]
               (when text
                 (try
                   (js->clj (js/JSON.parse text))
                   (catch :default _error
                     (json/read-json text)))))))

(defn write-text [file-path text]
  (-> (.mkdir (.-promises fs) (path/dirname file-path) #js {:recursive true})
      (task/then (fn [_] (.writeFile (.-promises fs) file-path text "utf8")))))

(defn write-private-text
  "Readable only by the file's owner, for secrets such as the hub's token."
  [file-path text]
  (let [owner-only-mode (js/parseInt "600" 8)
        ^js file-system (.-promises fs)]
    (-> (.mkdir file-system (path/dirname file-path) #js {:recursive true})
        (task/then (fn [_] (.writeFile file-system file-path text #js {:encoding "utf8" :mode owner-only-mode})))
        ;; An existing file keeps its mode, so it is set again.
        (task/then (fn [_] (.chmod file-system file-path owner-only-mode))))))

(defn path-within
  "With forward slashes. nil outside `folder`, \"\" for the folder itself."
  [folder file-path]
  (let [relative (path/relative folder file-path)]
    (when-not (or (string/starts-with? relative "..") (path/isAbsolute relative))
      (source/forward-slashes relative))))

(defn relative-path
  "`file-path` itself outside `folder`."
  [folder file-path]
  (or (path-within folder file-path) file-path))

(defn path-exists? [file-path]
  (.existsSync fs file-path))

(defn folder? [file-path]
  (boolean (some-> (.statSync fs file-path #js {:throwIfNoEntry false}) .isDirectory)))

(defn content-key
  "The git blob id, so files on disk share cache entries with history. Git
  for Windows checks files out with CRLF and stores them with LF."
  [text]
  (let [^js content (js/Buffer.from (string/replace text "\r\n" "\n") "utf8")]
    (-> (.createHash crypto "sha1")
        (.update (str "blob " (.-length content) "\u0000"))
        (.update content)
        (.digest "hex"))))

(defn stamp
  "Promise of the file's times, size, and inode."
  [file-path]
  ;; Every save asks for every file's, and fs.promises takes twice as long.
  (js/Promise. (fn [fulfill _reject]
                 (.stat fs file-path
                        (fn [_error ^js stats]
                          (fulfill (when (some-> stats .isFile)
                                     [(.-mtimeMs stats) (.-ctimeMs stats) (.-size stats) (.-ino stats)])))))))

(defn saved-at
  "In whole milliseconds, or nil without such a file."
  [file-path]
  (some-> (.statSync fs file-path #js {:throwIfNoEntry false}) .-mtimeMs js/Math.floor))

(defn- directory-entries [directory]
  (-> (.readdir (.-promises fs) directory #js {:withFileTypes true})
      (task/then (fn [entries] (vec entries)))
      (task/recover (fn [_error] []))))

(defn- relative-child [relative-directory ^js entry]
  (if (= "" relative-directory)
    (.-name entry)
    (str relative-directory "/" (.-name entry))))

(defn- sorted-entries [entries relative-directory rule-sets]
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
  "Promise of {:files :ignored-folders :ignored-files}, by each .gitignore
  and `base-rule-sets`. For folders outside git."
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
  "Like walk-tree, only the files passing `wanted-file?`."
  [root-directory base-rule-sets wanted-file?]
  (task/then (walk-tree root-directory base-rule-sets)
             (fn [{:keys [files]}] (filterv wanted-file? files))))

(defn files-under
  "Every file inside, ignored or not, but for .git."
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

(defn folder-children [root-directory relative-folder]
  (task/then (directory-entries (if (= "" relative-folder) root-directory (absolute-path root-directory relative-folder)))
             (fn [entries]
               (into []
                     (keep (fn [^js entry]
                             (cond
                               (.isDirectory entry) {:name (.-name entry) :folder? true}
                               (.isFile entry) {:name (.-name entry) :folder? false})))
                     entries))))
