(ns codecloud.presentation.scene
  "How pages, folder clouds, and lines look. The renderer only draws what
  this decides."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.pairing :as pairing]))

(defn label-parts
  "{:prefix :leaf}, without `root-prefix`, which the title already shows."
  ([node] (label-parts node nil))
  ([{full-name :name :as node} root-prefix]
   (let [separator (if (page/named-by-path? node) "/" ".")
         shown-name (if (and root-prefix
                             (string/starts-with? full-name root-prefix)
                             (> (count full-name) (count root-prefix)))
                      (subs full-name (count root-prefix))
                      full-name)
         last-index (string/last-index-of shown-name separator)]
     (if (and last-index (pos? last-index) (< last-index (dec (count shown-name))))
       {:prefix (subs shown-name 0 (inc last-index)) :leaf (subs shown-name (inc last-index))}
       {:prefix "" :leaf shown-name}))))

(defn- root-prefix
  "The first name segment most pages share, such as malli."
  [snapshot]
  (let [names (into [] (comp (remove page/named-by-path?) (map :name)) (vals (:namespaces snapshot)))
        first-segments (keep (fn [namespace-name]
                               (let [dot-index (string/index-of namespace-name ".")]
                                 (when (and dot-index (pos? dot-index)) (subs namespace-name 0 dot-index))))
                             names)
        [segment occurrences] (first (sort-by (comp - val) (frequencies first-segments)))
        least-namespaces 4
        majority 0.6]
    (when (and segment
               (>= (count names) least-namespaces)
               (>= occurrences (* majority (count names))))
      (str segment "."))))

(defn neighbor-ids [snapshot id]
  (let [node (get-in snapshot [:namespaces id])]
    (into #{} (concat (:requires node) (:required-by node)))))

(defn- words-of [query]
  (remove string/blank? (string/split (string/lower-case (or query "")) #"\s+")))

(defn- holds-each? [words text]
  (let [lowered (string/lower-case text)]
    (every? #(string/includes? lowered %) words)))

(defn search-matches
  "Pages whose name, with their namespace's, holds every word of `query`."
  [snapshot query]
  (let [words (words-of query)]
    (if (empty? words)
      #{}
      (into #{}
            (comp (filter (fn [[_id node]] (holds-each? words (str (:name node) " " (:namespace node)))))
                  (map key))
            (:namespaces snapshot)))))

(defn search-results
  "Those found by their own name first, the most important of them leading."
  [snapshot query candidate-ids]
  (let [words (words-of query)]
    (sort-by (fn [id]
               (let [{:keys [importance] page-name :name} (get-in snapshot [:namespaces id])]
                 [(not (holds-each? words page-name)) (- (or importance 0)) page-name]))
             (filter candidate-ids (search-matches snapshot query)))))

(defn- emphasis-for
  "From pushed back to 1. A lift dims what is unrelated, hovering only hints."
  [id directory {:keys [focused-id focused-neighbors lifted-folder hovered-id hovered-neighbors matches]}]
  (let [pushed-back 0.3]
    (cond
      (seq matches) (if (contains? matches id) 1.0 pushed-back)
      focused-id (cond (= id focused-id) 1.0
                       (contains? focused-neighbors id) 0.9
                       (= directory lifted-folder) 0.8
                       :else pushed-back)
      lifted-folder (if (= directory lifted-folder) 1.0 pushed-back)
      hovered-id (cond (= id hovered-id) 1.0
                       (contains? hovered-neighbors id) 0.95
                       :else 0.75)
      :else 1.0)))

(defn- emphasis-context [snapshot {:keys [focused-id lifted-folder hovered-id search]}]
  {:focused-id focused-id
   :focused-neighbors (when focused-id (neighbor-ids snapshot focused-id))
   :lifted-folder lifted-folder
   :hovered-id hovered-id
   :hovered-neighbors (when hovered-id (neighbor-ids snapshot hovered-id))
   :matches (when (:open? search) (search-matches snapshot (:query search)))})

(defn cyclic?
  "In a cycle its language refuses, drawn red."
  [node]
  (and (some? (:cycle-id node)) (not= :warning (:cycle-severity node))))

(defn looped?
  "In a cycle its language allows, drawn amber."
  [node]
  (and (some? (:cycle-id node)) (= :warning (:cycle-severity node))))

(defn- color-spec [{:keys [cycle-warning? parse-error?] in-cycle? :cyclic?} blend]
  {:blend blend :cyclic? in-cycle? :cycle-warning? cycle-warning? :parse-error? parse-error?})

(defn- ranks [snapshot visible-ids arrangement-key]
  (when (arrangement/ranked? arrangement-key)
    (zipmap (arrangement/ranked-ids snapshot visible-ids arrangement-key) (iterate inc 1))))

(defn several-languages? [snapshot]
  (> (count (set (map :language (vals (:namespaces snapshot))))) 1))

(defn language-tag
  "Such as py, in a cloud of several languages."
  [mixed? node]
  (when mixed?
    (:tag (catalog/language (page/language-of node)))))

(defn- shape-of
  "Kept from `earlier`, the page's base before, while its files are the same."
  [files character-width {kept :geometry :as earlier}]
  (if (and (identical? files (:files earlier)) (= character-width (:character-width kept)))
    kept
    (page/geometry files character-width)))

(defn page-bases
  "The parts of a page's look that only change with the snapshot, filter,
  arrangement, or font. `earlier` are the bases these follow, or nil."
  [snapshot arrangement-key visible-ids character-width earlier]
  (let [shared-prefix (root-prefix snapshot)
        mixed? (several-languages? snapshot)
        rank-of (ranks snapshot visible-ids arrangement-key)]
    (into {}
          (keep (fn [[id node]]
                  (when (contains? visible-ids id)
                    [id (merge (label-parts node shared-prefix)
                               {:id id
                                :kind (:kind node)
                                :importance (:importance node)
                                :rank (get rank-of id)
                                :language (page/language-of node)
                                :tag (language-tag mixed? node)
                                :geometry (shape-of (:files node) character-width (get earlier id))
                                :files (:files node)
                                :directory (page/directory node)
                                :cyclic? (cyclic? node)
                                :cycle-warning? (looped? node)
                                :parse-error? (boolean (:parse-error? node))})])))
          (:namespaces snapshot))))

(defn look-inputs
  "The cloud is restyled when this changes. Add any key `page-visuals` or
  `edge-visuals` starts to read."
  [{:keys [focused-id lifted-folder hovered-id search page-colors folder-hues active-layers dirty-paths lines-hidden?]}]
  [focused-id lifted-folder hovered-id (:open? search) (:query search) page-colors folder-hues active-layers dirty-paths
   lines-hidden?])

(defn page-visuals
  "Adds the look of the moment to `bases-by-id`."
  [snapshot ui-state bases-by-id]
  (let [context (emphasis-context snapshot ui-state)
        {:keys [page-colors folder-hues focused-id lifted-folder dirty-paths]} ui-state]
    (persistent!
     (reduce-kv (fn [visuals id {:keys [directory files] :as base}]
                  (assoc! visuals id (assoc base
                                            :color-spec (color-spec base (get page-colors id))
                                            :folder-hue (get folder-hues id)
                                            :lifted? (or (= id focused-id) (= directory lifted-folder))
                                            :emphasis (emphasis-for id directory context)
                                            :dirty? (boolean (some #(contains? dirty-paths (:path %)) files)))))
                (transient {})
                bases-by-id))))

(defn shaped-by-buffers
  "Sizes edited pages for their unsaved text. The page being edited keeps
  its columns."
  [visuals {:keys [buffers editing snapshot]} character-width]
  (if (or (empty? buffers) (not= :working-tree (:id snapshot)))
    visuals
    (persistent!
     (reduce-kv (fn [result id {:keys [files geometry] :as visual}]
                  (if (some #(contains? buffers (:path %)) files)
                    (let [edited? (= id (:namespace-id editing))
                          sized-files (mapv (fn [{:keys [path] :as file}]
                                              (if-let [{:keys [lines]} (get buffers path)]
                                                (merge (dissoc file :wrapped-lines :minimap-rows) (source/line-measures lines))
                                                file))
                                            files)]
                      (assoc! result id (assoc visual
                                               :files sized-files
                                               :geometry (page/geometry sized-files character-width
                                                                        (when edited? (:columns editing)))
                                               :base-size [(:width geometry) (:height geometry)]
                                               :edited? edited?)))
                    result))
                (transient visuals)
                visuals))))

(defn shaped-as-committed
  "Keeps the page's columns, so it grows or shrinks downward."
  [visuals {:keys [namespace-id files]} character-width]
  (if-let [{:keys [geometry] :as visual} (get visuals namespace-id)]
    (let [sized-files (mapv (fn [{:keys [path] :as file}]
                              (if-let [measures (get files path)]
                                (merge (dissoc file :wrapped-lines :minimap-rows) measures)
                                file))
                            (:files visual))]
      (assoc visuals namespace-id (assoc visual
                                         :files sized-files
                                         :geometry (page/geometry sized-files character-width (:columns geometry))
                                         :base-size (or (:base-size visual) [(:width geometry) (:height geometry)])
                                         :committed? true)))
    visuals))

(defn shaped-side-by-side
  "`pages` is {id page} from side-by-side/page. Each grows from its middle,
  so one brought closer stays centered. :own-geometry is what it goes back
  to, as when it is edited."
  [visuals pages]
  (reduce-kv (fn [result id {{:keys [width height] :as geometry} :geometry :keys [line-rows own-side]}]
               (if-let [visual (get result id)]
                 (assoc result id (assoc visual
                                         :geometry geometry
                                         :own-geometry (:geometry visual)
                                         :line-rows line-rows
                                         :own-side own-side
                                         :base-size [width height]
                                         :committed? true))
                 result))
             visuals
             pages))

(defn pinned-shapes
  "One column, as in an editor."
  [visuals pinned-ids character-width]
  (reduce (fn [result id]
            (if-let [{:keys [files] :as visual} (get result id)]
              (assoc result id (assoc visual :geometry (page/geometry files character-width 1) :pinned? true))
              result))
          visuals
          pinned-ids))

(defn directory-label [directory cloud-name]
  (if (= "" directory)
    {:prefix "" :leaf (or cloud-name "top level")}
    (let [slash-index (string/last-index-of directory "/")]
      (if slash-index
        {:prefix (subs directory 0 (inc slash-index)) :leaf (subs directory (inc slash-index))}
        {:prefix "" :leaf directory}))))

(defn- mean-hue
  "Folder hues never cross zero degrees, so a plain mean works."
  [members]
  (let [hues (keep :folder-hue members)]
    (when (seq hues)
      (/ (reduce + hues) (count hues)))))

(defn directory-visuals
  "{path {:member-ids :emphasis :hue :prefix :leaf}}."
  [visuals cloud-name]
  (into {}
        (map (fn [[directory members]]
               [directory (merge (directory-label directory cloud-name)
                                 {:path directory
                                  :member-ids (mapv :id (sort-by :id members))
                                  :emphasis (reduce max 0 (map :emphasis members))
                                  :hue (mean-hue members)})]))
        (group-by :directory (vals visuals))))

(defn drawn-edges
  "Marks edges :into-declaration?. Using a source through its header draws
  one line, to the header."
  [snapshot]
  (let [namespaces (:namespaces snapshot)
        shown-through (pairing/reached-through-partners (:edges snapshot) namespaces)]
    (into []
          (comp (remove (fn [{:keys [from to kind]}] (and (= :implicit kind) (contains? shown-through [from to]))))
                (map (fn [{:keys [to] :as edge}]
                       (cond-> edge (pairing/declaration? (get namespaces to)) (assoc :into-declaration? true)))))
          (:edges snapshot))))

(defn edge-bases
  "The drawn edges between visible pages, which only change when page-bases do."
  [snapshot visible-ids]
  (filterv (fn [{:keys [from to]}] (and (contains? visible-ids from) (contains? visible-ids to)))
           (drawn-edges snapshot)))

(def quiet-edge-kinds
  "Drawn fainter, since nothing is loaded."
  #{:alias :implicit :link})

(defn edge-visuals
  "The look of each line, brightest at the lifted or hovered page."
  [snapshot {:keys [focused-id hovered-id search arrangement active-layers lines-hidden?]} edge-bases]
  (let [anchor-id (or focused-id hovered-id)
        searching? (and (:open? search) (seq (search-matches snapshot (:query search))))
        wall-share (if (arrangement/ranked? arrangement) 0.35 1)
        by-language? (contains? active-layers :language)
        look (fn [{:keys [from to cross-language? kind cycle-warning? into-declaration?] in-cycle? :cyclic?}]
               (let [anchored? (and (some? anchor-id) (or (= from anchor-id) (= to anchor-id)))
                     heavy? (and by-language? cross-language?)
                     quiet? (contains? quiet-edge-kinds kind)
                     base-emphasis (cond in-cycle? 1.0
                                         heavy? wall-share
                                         quiet? (* wall-share 0.5)
                                         :else (* wall-share 0.8))
                     emphasis (cond
                                searching? (* 0.4 base-emphasis)
                                anchored? 1.0
                                focused-id (* 0.2 base-emphasis)
                                hovered-id (* 0.6 base-emphasis)
                                :else base-emphasis)]
                 {:from from
                  :to to
                  :cyclic? in-cycle?
                  :cycle-warning? cycle-warning?
                  :into-declaration? into-declaration?
                  :alpha (* emphasis (cond in-cycle? 1.0 cycle-warning? 0.9 anchored? 0.95 heavy? 0.85 quiet? 0.4 :else 0.6))
                  :width (cond in-cycle? 4.0 heavy? 3.6 cycle-warning? 3.2 anchored? 3.0 quiet? 1.6 :else 2.2)
                  :flow (cond in-cycle? 1.0 cycle-warning? 0.8 anchored? 0.7 heavy? 0.5 :else 0.15)}))]
    (if lines-hidden? [] (mapv look edge-bases))))

(defn layout-radius
  "Pages always face the camera, so half the diagonal is about right."
  [{:keys [radius]}]
  (let [spacing-share 0.9]
    (* spacing-share radius)))

(defn layout-nodes [visuals]
  (mapv (fn [[id {:keys [geometry directory]}]]
          {:id id
           :radius (layout-radius geometry)
           :group directory
           :parent-group (source/directory-of directory)})
        (sort-by key visuals)))

(defn layout-links
  "Hidden lines still pull."
  [edge-bases]
  (mapv #(select-keys % [:from :to]) edge-bases))
