(ns codecloud.languages.clojure.link
  "Which page a file is on, and which one it means by a namespace. Several
  files may declare the same one, as a project and its copy do in one cloud,
  or notes that begin with the ns form of what they are about."
  (:require [clojure.string :as string]
            [codecloud.languages.clojure.resolve :as resolve]
            [codecloud.languages.links :as links]
            [codecloud.model.graph :as graph]
            [codecloud.model.source :as source]))

;; Pages of files

(defn- declared-twice
  "{folder #{[namespace dialect]}} of what several files declare for the same
  dialect, for each folder they are in. Names without a dot are left out,
  since most projects have a user or a build."
  [files]
  (let [declared-by (->> files
                         (filter #(string/includes? (:namespace %) "."))
                         (filter resolve/fits?)
                         (group-by (juxt :namespace :dialect)))]
    (reduce (fn [below [folder declared]] (update below folder (fnil conj #{}) declared))
            {}
            (for [[declared own-files] declared-by
                  :when (next own-files)
                  {:keys [path]} own-files
                  folder (take-while seq (iterate source/directory-of (source/directory-of path)))]
              [folder declared]))))

(defn- copies?
  "Whether the folders where two paths part each hold a copy of one project,
  and not a client and its server. `twice` is what `declared-twice` gives."
  [twice path other-path]
  (let [shared (source/shared-folders path other-path)
        parted (fn [some-path] (get twice (string/join "/" (take (inc shared) (string/split some-path #"/"))) #{}))]
    (boolean (some (parted path) (parted other-path)))))

(defn- parts-of-one?
  "Whether two files may make up a namespace, as its .clj and its .cljs do,
  side by side or in two source folders. A .cljc is for both platforms, so
  one in a folder further off is another version."
  [twice {:keys [path dialect] :as file} {other-path :path other-dialect :dialect :as other}]
  (and (not= dialect other-dialect)
       (or (= (source/without-extension path) (source/without-extension other-path))
           (let [folders (map resolve/source-folder [file other])]
             (and (every? some? folders)
                  (or (not (contains? #{dialect other-dialect} "cljc")) (apply = (map source/directory-of folders)))
                  (not (copies? twice path other-path)))))))

(defn- by-dialects
  "[[file]], at most one of each dialect to a page. The nearest join first,
  so a project and its copy each keep their own."
  [twice files]
  (let [part? (partial parts-of-one? twice)
        pairs (for [[file & others] (take-while seq (iterate next files))
                    other others
                    :when (part? file other)]
                [file other])
        joined (fn [page-of [file other]]
                 (let [[page other-page] (map page-of [file other])
                       both (sort-by :path (into page other-page))]
                   (if (every? (fn [member] (every? (partial part? member) other-page)) page)
                     (into page-of (map (fn [member] [member both])) both)
                     page-of)))]
    (->> pairs
         (sort-by (fn [[file other]] (- (source/shared-folders (:path file) (:path other)))))
         (reduce joined (into {} (map (juxt identity vector)) files))
         vals
         distinct)))

(defn- with-continued
  "A file that starts with in-ns goes with the namespace's own file when it
  lies in that one's folder, where load finds it."
  [pages {:keys [path] :as file}]
  (let [folder-holds? (fn [page] (some #(source/inside? path (source/directory-of (:path %))) page))
        home (first (sort-by (fn [page] (- (source/shared-folders path (:path (first page))))) (filter folder-holds? pages)))]
    (if home
      (conj (remove #{home} pages) (concat home [file]))
      (conj pages [file]))))

(defn- standing
  "Sorts the page that is to have the namespace's name first. An ignored one
  comes last, so that none of the cloud's own pages is renamed when the
  viewer brings it in. Of the others it is the one where Clojure would look,
  then the one in the cloud file's :main-folder, then the one in a source
  folder, then the one the fewest folders down, then the alphabet's first."
  [main-folder page]
  (let [source-folder-names #{"src" "source" "sources"}
        path (:path (first page))
        folders-and-name (string/split (string/lower-case (source/without-extension path)) #"/")]
    [(every? :ignored? page)
     (not-any? resolve/fits? page)
     (not-any? #(and main-folder (source/inside? (:path %) main-folder)) page)
     (not-any? source-folder-names (pop folders-and-name))
     folders-and-name
     path]))

(defn- pages-of
  "{path page}. One page goes by the namespace, the others by their paths."
  [twice main-folder [declared files]]
  (let [ordered (sort-by :path files)
        own-files (or (seq (remove :continues? ordered)) ordered)
        pages (reduce with-continued (by-dialects twice own-files) (remove (set own-files) ordered))]
    (into {}
          (comp (map-indexed (fn [index page]
                               (let [unit (if (zero? index) declared (:path (first page)))]
                                 (map (fn [{:keys [path]}] [path unit]) page))))
                cat)
          (sort-by (partial standing main-folder) pages))))

;; What files mean

(defn- seen-by-others [facts]
  (select-keys facts [:path :namespace :dialect :continues? :ignored?]))

(defn- declared-pages
  "{:page-of {path page}} of the namespaces that several files declare, and
  the :shared ones that came to several pages."
  [files _manifests {:keys [main-folder]}]
  (let [declaring (map seen-by-others (filter :namespace files))
        several (filter (comp next val) (group-by :namespace declaring))
        page-of (into {} (map (partial pages-of (declared-twice declaring) main-folder)) several)]
    {:page-of page-of
     :shared (resolve/shared-namespaces (for [{:keys [path] :as file} (mapcat val several)]
                                          (assoc file :unit (get page-of path))))}))

(defn- namespace-of [qualified-name]
  (first (graph/split-qualified-name qualified-name)))

(defn- with-pages-meant
  "`meant` is {namespace page}."
  [{:keys [references] :as facts} meant]
  (let [leads-there? (fn [[qualified-name]] (contains? meant (namespace-of qualified-name)))]
    (-> facts
        (assoc :pages-meant meant
               :references (into {} (remove leads-there?) references)
               :resolved-references (reduce (fn [resolved [qualified-name use-count]]
                                              (let [[declared definition-name] (graph/split-qualified-name qualified-name)]
                                                (assoc-in resolved [(get meant declared) definition-name] use-count)))
                                            {}
                                            (filter leads-there? references)))
        (update :requirements (partial mapv (fn [{:keys [target js-module?] :as requirement}]
                                              (if js-module? requirement (assoc requirement :target (get meant target target)))))))))

(defn- with-page [{:keys [page-of shared]} {:keys [path requirements references] own-namespace :namespace :as facts}]
  (let [own-page (get page-of path (:unit-id facts))
        named (into #{}
                    (filter #(contains? shared %))
                    (concat (map :target (remove :js-module? requirements)) (map namespace-of (keys references))))
        meant (into {}
                    (keep (fn [declared]
                            (let [page (if (= own-namespace declared) own-page (resolve/page-meant shared path declared))]
                              (when (not= declared page) [declared page]))))
                    named)]
    (cond-> (assoc facts :unit-id own-page)
      (seq meant) (with-pages-meant meant))))

(def with-pages
  "Tells files of the same namespace apart."
  (links/keeping {:seen-by-others seen-by-others
                  :project declared-pages
                  :lead with-page}))
