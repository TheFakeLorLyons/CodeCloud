(ns codecloud.agents.cloud-tools.common
  "What the cloud's tools share: wording, arguments, paths, and finding
  pages and definitions."
  (:require [clojure.string :as string]
            [codecloud.counting :refer [counted]]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source :refer [forward-slashes]]
            [codecloud.presentation.page :as page]))

;; The tools as agents see them

(def read-only
  "Tells clients they may run a tool without asking."
  {"readOnlyHint" true "openWorldHint" false})

(def marking
  "For tools that only change what the cloud shows."
  {"readOnlyHint" false "destructiveHint" false "idempotentHint" false "openWorldHint" false})

(def page-property
  {"type" "string"
   "description" "A page: a namespace such as app.core, or a file's path, absolute or relative to the workspace folder"})

;; Wording

(defn hundredths
  "The same text on every platform."
  [value]
  (let [scaled (Math/round (* 100.0 (double value)))]
    (str (quot scaled 100) "." (when (< (rem scaled 100) 10) "0") (rem scaled 100))))

(defn line-span [line end-line]
  (if (or (nil? end-line) (= line end-line))
    (str "line " line)
    (str "lines " line "-" end-line)))

(defn some-of
  "The first `most-listed`, and how many more there are."
  [items most-listed]
  (let [total (count items)]
    (str (string/join ", " (take most-listed items))
         (when (> total most-listed) (str ", and " (- total most-listed) " more")))))

(defn language-label [language-id]
  (:label (catalog/language language-id)))

(defn kind-word [node]
  (case (:kind node)
    :namespace "namespace"
    :script "script"
    "file"))

;; Arguments

(defn text-argument [arguments argument-key]
  (let [value (get arguments argument-key)]
    (if (string? value) (string/trim value) "")))

(defn count-argument [arguments argument-key default lowest highest]
  (let [value (get arguments argument-key)]
    (if (number? value) (min highest (max lowest (int value))) default)))

;; Paths

(def absolute-start
  "A slash, or a Windows drive."
  #"^(?:/|[A-Za-z]:/)")

(defn- normalized-path
  "Follows . and .., or nil when it climbs out."
  [path-text]
  (let [start (re-find absolute-start path-text)
        steps (reduce (fn [kept step]
                        (case step
                          ("" ".") kept
                          ".." (if (seq kept) (pop kept) (reduced nil))
                          (conj kept step)))
                      []
                      (string/split (subs path-text (count (or start ""))) #"/"))]
    (when steps (str start (string/join "/" steps)))))

(defn within-folder
  "Relative to `folder`, or nil outside it."
  [folder absolute-path]
  (let [folder (string/replace folder #"/+$" "")
        fold (if (re-find #"^[A-Za-z]:/" folder) string/lower-case identity)]
    (cond
      (= (fold folder) (fold absolute-path)) ""
      (string/starts-with? (fold absolute-path) (fold (str folder "/"))) (subs absolute-path (inc (count folder))))))

(defn cloud-paths
  "The relative paths `given` may mean: as written, and within each
  workspace folder."
  [{:keys [root workspace-roots]} given]
  (let [root (forward-slashes (or root ""))
        given (forward-slashes given)]
    (if (re-find absolute-start given)
      (keep identity [(some->> (normalized-path given) (within-folder root))])
      (distinct (keep identity (cons (normalized-path given)
                                     (for [workspace-root workspace-roots]
                                       (some->> (normalized-path (str (forward-slashes workspace-root) "/" given))
                                                (within-folder root)))))))))

(defn file-index
  "{path {:page-id :language}}."
  [snapshot]
  (into {}
        (for [[page-id node] (:namespaces snapshot)
              {:keys [path language]} (:files node)]
          [path {:page-id page-id :language (or language (page/language-of node))}])))

;; Finding pages and definitions

(defn- ids-ending-with
  "As core for orchard.core."
  [snapshot given]
  (let [wanted (string/lower-case (forward-slashes given))
        ends? (fn [candidate]
                (let [lowered (string/lower-case candidate)]
                  (or (string/ends-with? lowered (str "." wanted))
                      (string/ends-with? lowered (str "/" wanted)))))]
    (into (sorted-set)
          (keep (fn [[id node]] (when (or (ends? id) (some (comp ends? :path) (:files node))) id)))
          (:namespaces snapshot))))

(defn- ids-holding [snapshot given]
  (let [wanted (string/lower-case given)]
    (into (sorted-set) (filter #(string/includes? (string/lower-case %) wanted)) (keys (:namespaces snapshot)))))

(defn find-page
  "{:id} or {:error}. `given` is an id, a file's path, or the end of either
  when only one page ends so."
  [{:keys [snapshot] :as context} given]
  (let [most-listed 12]
    (cond
      (string/blank? given) {:error "Name a page: a namespace such as app.core, or a file's path."}
      (contains? (:namespaces snapshot) given) {:id given}
      :else
      (let [files (file-index snapshot)]
        (if-let [page-id (some #(get-in files [% :page-id]) (cloud-paths context given))]
          {:id page-id}
          (let [endings (ids-ending-with snapshot given)]
            (case (count endings)
              1 {:id (first endings)}
              0 (let [similar (ids-holding snapshot given)]
                  {:error (str "No page is named " given " or holds a file at that path."
                               (when (seq similar) (str " Pages whose names hold it: " (some-of similar most-listed) ".")))})
              {:error (str given " could mean " (some-of endings most-listed) ". Name one of them.")})))))))

(defn- definition-named [node definition-name]
  (some #(when (= definition-name (:name %)) %) (:definitions node)))

(defn find-definition
  "{:id :definition} or {:error}. The \"name\" is app.db/save!, or bare
  with a \"page\", or bare when only one page defines it."
  [{:keys [snapshot] :as context} arguments]
  (let [given (text-argument arguments "name")
        page-given (text-argument arguments "page")
        nodes (:namespaces snapshot)
        most-listed 15]
    (cond
      (string/blank? given)
      {:error "Name a definition, such as app.db/save!."}

      (seq page-given)
      (let [{:keys [id error]} (find-page context page-given)
            bare (subs given (inc (or (string/last-index-of given "/") -1)))]
        (cond
          error {:error error}
          (definition-named (get nodes id) given) {:id id :definition (definition-named (get nodes id) given)}
          (definition-named (get nodes id) bare) {:id id :definition (definition-named (get nodes id) bare)}
          :else {:error (str id " defines nothing named " given ".")}))

      :else
      (let [slash-splits (for [index (reverse (keep-indexed (fn [index character] (when (= \/ character) index)) given))
                               :when (< 0 index (dec (count given)))]
                           [(subs given 0 index) (subs given (inc index))])
            qualified (some (fn [[page-part name-part]]
                              (let [{:keys [id]} (find-page context page-part)]
                                (when-let [definition (when id (definition-named (get nodes id) name-part))]
                                  {:id id :definition definition})))
                            slash-splits)
            definers (when-not qualified
                       (sort (keep (fn [[id node]] (when (definition-named node given) id)) nodes)))]
        (cond
          qualified qualified
          (= 1 (count definers)) {:id (first definers) :definition (definition-named (get nodes (first definers)) given)}
          (seq definers) {:error (str (count definers) " pages define " given ": "
                                      (some-of (map #(str % "/" given) definers) most-listed)
                                      ". Name it with its page.")}
          :else (let [wanted (string/lower-case given)
                      similar (sort (for [[id node] nodes
                                          {definition-name :name} (:definitions node)
                                          :when (string/includes? (string/lower-case definition-name) wanted)]
                                      (str id "/" definition-name)))]
                  {:error (str "No page defines " given "."
                               (when (seq similar) (str " Definitions whose names hold it: " (some-of similar most-listed) ".")))}))))))

(defn definition-around
  "The innermost, or nil."
  [node path line]
  (->> (:definitions node)
       (filter (fn [{definition-path :path start :line end :end-line}]
                 (and (= path definition-path) start (<= start line (or end start)))))
       (sort-by (fn [{start :line end :end-line}] (- (or end start) start)))
       first))

(defn page-label
  "The id, with the file's path for a namespace."
  [node]
  (if (page/named-by-path? node)
    (:id node)
    (str (:id node) " (" (:path (page/primary-file node)) ")")))

(defn page-lines [node]
  (get-in node [:metrics :lines] 0))

(defn text-lines [text]
  (source/split-lines (source/normalize-text text)))

(defn clipped
  "Trimmed too."
  [text longest]
  (let [trimmed (string/trim text)]
    (if (> (count trimmed) longest) (str (subs trimmed 0 longest) "…") trimmed)))

(defn folder-label [directory]
  (if (= "" directory) "." directory))

(defn cycle-chain [found-cycle]
  (string/join " → " (:path found-cycle)))

;; page_details

(defn edge-note
  "As (load, 4 uses)."
  [{:keys [kind reference-count cross-language?]}]
  (str "(" (string/join ", " (remove nil? [(name (or kind :load))
                                           (when cross-language? "across languages")
                                           (when (pos? (or reference-count 0)) (counted reference-count "use"))]))
       ")"))

(defn edges-by-ends [snapshot]
  (into {} (map (juxt (juxt :from :to) identity)) (:edges snapshot)))

(defn cloud-relative
  "Leaves a path outside the cloud as it is."
  [{:keys [root]} absolute-path]
  (when absolute-path
    (let [given (forward-slashes absolute-path)]
      (or (some-> root forward-slashes (within-folder given) not-empty) given))))
