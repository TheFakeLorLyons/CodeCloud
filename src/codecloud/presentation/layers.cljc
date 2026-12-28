(ns codecloud.presentation.layers
  "Color layers. A page blends the colors of every layer that is on. A
  layer has :key, :label, :prepare, :color, :describe, and :legend, and may
  have :weight, :recolor, :entry, and :alone?, which mutes the others."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.selection :as selection]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.steps :as steps]))

;; Blending

(def ^:private reserved-reds
  "Hues kept for cycles and parse errors."
  [15 45])

(defn- reserved-red? [hue]
  (let [[least most] reserved-reds]
    (< least hue most)))

(defn- clear-of-reserved-reds [hue parts]
  (let [[least most] reserved-reds]
    (if (and (reserved-red? hue) (not-any? (fn [[_ [_ _ part-hue]]] (reserved-red? part-hue)) parts))
      (if (< hue (/ (+ least most) 2)) least most)
      hue)))

(defn blend
  "Mixes [weight oklch] pairs in Oklab. Keeps half the chroma that opposing
  hues cancel."
  [weighted-colors]
  (let [present (filterv (fn [[weight oklch]] (and oklch (pos? weight))) weighted-colors)]
    ;; One pass, as every page is blended again for each commit.
    (loop [remaining (seq present)
           total 0.0
           lightness-sum 0.0
           green-red-sum 0.0
           blue-yellow-sum 0.0
           chroma-sum 0.0]
      (if remaining
        (let [[weight oklch] (first remaining)
              [lightness green-red blue-yellow] (color/oklch->oklab oklch)]
          (recur (next remaining)
                 (+ total weight)
                 (+ lightness-sum (* weight lightness))
                 (+ green-red-sum (* weight green-red))
                 (+ blue-yellow-sum (* weight blue-yellow))
                 (+ chroma-sum (* weight (nth oklch 1)))))
        (when (pos? total)
          (let [lightness (/ lightness-sum total)
                green-red (/ green-red-sum total)
                blue-yellow (/ blue-yellow-sum total)
                mixed-chroma (Math/sqrt (+ (* green-red green-red) (* blue-yellow blue-yellow)))
                mean-chroma (/ chroma-sum total)
                kept-share 0.5
                canceled-below 0.0001]
            [lightness
             (+ mixed-chroma (* kept-share (- mean-chroma mixed-chroma)))
             (if (> mixed-chroma canceled-below)
               (clear-of-reserved-reds (nth (color/oklab->oklch [lightness green-red blue-yellow]) 2) present)
               (nth (second (apply max-key first present)) 2))]))))))

(defn- blend-themes [weighted]
  (when (seq weighted)
    {:day (blend (map (fn [[weight colors]] [weight (:day colors)]) weighted))
     :night (blend (map (fn [[weight colors]] [weight (:night colors)]) weighted))}))

;; Folders

(defn- folder-key [path]
  (vec (remove string/blank? (string/split path #"/"))))

(defn folder-path [node]
  (folder-key (page/directory node)))

(defn folder-name [folders]
  (if (empty? folders) "top level" (string/join "/" folders)))

(defn- tree-order
  "Sorts each folder just before those inside it."
  [folders]
  (string/join "\u0000" folders))

(defn- tone
  "Steps alternate light and dark, so neighbors differ in more than hue."
  [hue step]
  (let [day-lightness [0.54 0.68 0.46 0.61 0.74]
        night-lightness [0.72 0.86 0.64 0.79 0.92]
        index (mod step (count day-lightness))
        day-chroma 0.15
        night-chroma 0.14]
    {:day [(nth day-lightness index) day-chroma hue]
     :night [(nth night-lightness index) night-chroma hue]}))

(defn- folder-colors
  "{path {:day :night}}. Hues spread evenly in file-tree order."
  [paths]
  (let [ordered (sort-by tree-order paths)
        folder-count (count ordered)
        first-hue 65
        hue-range 270]
    (into {}
          (map-indexed (fn [index folders]
                         [folders (tone (+ first-hue (* hue-range (/ (+ index 0.5) folder-count))) index)]))
          ordered)))

(defn- largest-folders [page-counts most]
  (->> page-counts
       (sort-by (fn [[folders page-count]] [(- page-count) (tree-order folders)]))
       (take most)))

(defn- with-chosen-folders [context overrides]
  (update context :colors merge
          (into {} (map (fn [[path colors]] [(folder-key path) colors])) (get overrides :folder))))

(defn- folder-context [snapshot]
  (let [listed 8
        path-of-directory (memoize folder-key)
        folders (update-vals (:namespaces snapshot) (comp path-of-directory page/directory))
        page-counts (frequencies (vals folders))]
    {:colors (folder-colors (keys page-counts))
     :folders folders
     :largest (largest-folders page-counts listed)}))

;; Languages

(defn- color-family [language-id]
  (if (catalog/analyzed? language-id) (catalog/language-family language-id) :unclassified))

(defn- language-families
  "[{:family :label}], most pages first."
  [snapshot]
  (->> (frequencies (map page/language-of (vals (:namespaces snapshot))))
       (group-by (comp color-family key))
       (map (fn [[family members]]
              (let [ordered (sort-by (fn [[language-id page-count]] [(- page-count) (name language-id)]) members)
                    named (collections/spoken-list (map (comp :label catalog/language key) ordered))]
                {:family family
                 :label (if (= :unclassified family) (str "Unclassified: " named) named)
                 :page-count (reduce + (map val members))})))
       (sort-by (juxt #(= :unclassified (:family %)) (comp - :page-count) :label))
       (mapv #(dissoc % :page-count))))

(defn- family-color [{:keys [chosen]} family]
  (or (get chosen family)
      {:day (palette/language-accent :day family) :night (palette/language-accent :night family)}))

;; Built-in layers

(def language-layer
  {:key :language
   :label "Language"
   :kind :category
   :prepare (fn [snapshot] {:families (language-families snapshot)})
   :recolor (fn [context overrides] (assoc context :chosen (get overrides :language)))
   :color (fn [context node] (family-color context (color-family (page/language-of node))))
   :entry (fn [_context node] (color-family (page/language-of node)))
   :entry-color family-color
   :describe (fn [_context node]
               (let [language-id (page/language-of node)
                     language-label (:label (catalog/language language-id))]
                 (if (catalog/analyzed? language-id) language-label (str language-label ", unclassified"))))
   :legend (fn [{:keys [families] :as context}]
             (for [{:keys [family label]} families]
               (merge {:label label :target [:language family]} (family-color context family))))})

(def folder-layer
  {:key :folder
   :label "Folder"
   :kind :category
   :prepare folder-context
   :recolor with-chosen-folders
   :color (fn [{:keys [colors]} node] (get colors (folder-path node)))
   :entry (fn [_context node] (string/join "/" (folder-path node)))
   :entry-color (fn [{:keys [colors]} entry] (get colors (folder-key entry)))
   :describe (fn [_context node] (folder-name (folder-path node)))
   :legend (fn [{:keys [colors largest]}]
             (for [[folders] largest]
               (merge {:label (folder-name folders) :target [:folder (string/join "/" folders)]}
                      (get colors folders))))})

(defn- linked-pages
  "[word ids]: who uses it, or when nobody does, what it uses."
  [{:keys [id required-by requires]}]
  (let [users (remove #(= id %) required-by)]
    (if (seq users)
      ["used by" users]
      ["uses" (remove #(= id %) requires)])))

(def dependents-layer
  {:key :dependents
   :label "Dependents"
   :kind :category
   :prepare folder-context
   :recolor with-chosen-folders
   :color (fn [{:keys [colors folders]} node]
            (let [[_ linked] (linked-pages node)]
              (blend-themes (keep (fn [[folder page-count]] (some->> (get colors folder) (vector page-count)))
                                  (frequencies (keep folders linked))))))
   :describe (fn [{:keys [folders]} node]
               (let [[word linked] (linked-pages node)
                     listed 3
                     counts (sort-by (fn [[linked-folder page-count]] [(- page-count) linked-folder])
                                     (frequencies (keep #(some-> (get folders %) folder-name) linked)))]
                 (when (seq counts)
                   (str word " " (string/join ", " (map (fn [[linked-folder page-count]] (str linked-folder " " page-count))
                                                       (take listed counts)))))))
   :legend (fn [{:keys [colors largest]}]
             (for [[folders] largest]
               (merge {:label (str "used by " (folder-name folders)) :target [:folder (string/join "/" folders)]}
                      (get colors folders))))})

(defn- measurement
  "`metric` is :importance, a measurement, or [:flag name]."
  [metric node]
  (cond
    (= :importance metric) (:importance node 0)
    (vector? metric) (get-in node [:flag-counts (second metric)] 0)
    :else (get-in node [:metrics metric] 0)))

(def ^:private text-metrics
  "What any page has. The rest need an adapter."
  #{:lines :flags :changed-lines})

(defn- measured? [metric node]
  (or (contains? text-metrics metric) (vector? metric) (catalog/analyzed? (page/language-of node))))

(defn- rounded [value]
  (let [hundredths 100.0]
    (/ (Math/round (* hundredths value)) hundredths)))

(defn- heat-layer
  "Shades from `low` to `high`. :from-zero? starts at zero instead of the
  smallest page, and :least-share is the least any page above zero gets."
  [{layer-key :key :keys [label metric low high log-scale? from-zero? least-share unit low-label high-label]}]
  (let [scaled (fn [node]
                 (let [value (max 0 (measurement metric node))]
                   (if log-scale? (Math/log (inc value)) value)))]
    {:key layer-key
     :label label
     :kind :heat
     :prepare (fn [snapshot]
                (let [nodes (vals (:namespaces snapshot))
                      values (map scaled (filter #(measured? metric %) nodes))]
                  {:least (if (and (seq values) (not from-zero?)) (reduce min values) 0)
                   :most (reduce max 0 values)
                   :low low
                   :high high
                   :unclassified? (not-every? #(measured? metric %) nodes)}))
     :recolor (fn [context overrides] (merge context (select-keys (get overrides layer-key) [:low :high])))
     :color (fn [{:keys [least most] ramp-low :low ramp-high :high} node]
              (if (measured? metric node)
                (let [ranged (if (> most least) (/ (- (scaled node) least) (- most least)) 0)
                      share (if (and least-share (pos? (measurement metric node)))
                              (+ least-share (* (- 1 least-share) ranged))
                              ranged)]
                  {:day (color/mix-oklch (:day ramp-low) (:day ramp-high) share)
                   :night (color/mix-oklch (:night ramp-low) (:night ramp-high) share)})
                palette/unclassified))
     :entry-color (fn [context entry] (get context entry))
     :describe (fn [_context node]
                 (if (measured? metric node)
                   (let [value (rounded (measurement metric node))]
                     (str (if (== value (Math/round value)) (Math/round value) value) (when unit (str " " unit))))
                   "unclassified"))
     :legend (fn [{:keys [unclassified?] :as context}]
               (cond-> {:low (:low context) :high (:high context)
                        :low-label (or low-label "less") :high-label (or high-label "more")
                        :low-target [layer-key :low] :high-target [layer-key :high]}
                 unclassified? (assoc :unclassified palette/unclassified)))}))

(defn- theme-pair [low-key high-key]
  [{:day (palette/color-of :day low-key) :night (palette/color-of :night low-key)}
   {:day (palette/color-of :day high-key) :night (palette/color-of :night high-key)}])

(def ^:private importance-layer
  (let [[low high] (theme-pair :importance-low :importance-high)]
    (heat-layer {:key :importance :label "Importance" :metric :importance :low low :high high
                 :low-label "minor" :high-label "central"})))

(def complection-layer
  (let [[low high] (theme-pair :complection-low :complection-high)]
    (heat-layer {:key :complection :label "Complection" :metric :complection :low low :high high
                 :unit "points" :low-label "plain" :high-label "tangled"})))

(def length-layer
  (let [[low high] (theme-pair :length-low :length-high)]
    (heat-layer {:key :length :label "Length" :metric :lines :log-scale? true :low low :high high
                 :unit "lines" :low-label "short" :high-label "long"})))

(def changes-layer
  "Mutes the others, which would hide what changed."
  (let [[low high] (theme-pair :changes-low :changes-high)
        ;; Sets a one-line change clearly apart from an unchanged page.
        smallest-change-share 0.35]
    (assoc (heat-layer {:key :changes :label "Changes" :metric :changed-lines :low low :high high
                        :log-scale? true :from-zero? true :least-share smallest-change-share
                        :low-label "unchanged" :high-label "most changed"})
           :alone? true
           :describe (fn [_context node]
                       (let [changed-lines (get-in node [:metrics :changed-lines] 0)]
                         (case changed-lines
                           0 "unchanged"
                           1 "1 line changed"
                           (str changed-lines " lines changed")))))))

(def built-in
  [language-layer folder-layer dependents-layer importance-layer complection-layer length-layer changes-layer])

;; Layers from the cloud file

(def named-colors
  "What a cloud file may name."
  {"red" {:day [0.58 0.19 28] :night [0.70 0.17 28]}
   "orange" {:day [0.66 0.17 52] :night [0.78 0.15 55]}
   "yellow" {:day [0.80 0.15 98] :night [0.90 0.14 100]}
   "green" {:day [0.58 0.16 145] :night [0.72 0.16 148]}
   "teal" {:day [0.64 0.12 185] :night [0.80 0.12 188]}
   "blue" {:day [0.52 0.16 258] :night [0.68 0.15 258]}
   "purple" {:day [0.55 0.17 300] :night [0.76 0.14 303]}
   "pink" {:day [0.62 0.17 345] :night [0.78 0.14 348]}
   "brown" {:day [0.48 0.10 60] :night [0.62 0.10 62]}
   "gray" {:day [0.60 0.01 250] :night [0.72 0.01 250]}})

(defn color-named
  "Hex colors are brightened to read at night."
  [text]
  (when (string? text)
    (or (get named-colors (string/lower-case text))
        (when (re-matches #"#[0-9a-fA-F]{6}" text)
          (let [oklch (color/rgb->oklch (color/hex->rgb text))
                least-night-lightness 0.66]
            {:day oklch :night (update oklch 0 max least-night-lightness)})))))

(defn- pattern-layer [{layer-key :key :keys [label patterns color]}]
  (let [scope (selection/compile-selection {:include patterns :ignore []})
        matches? (fn [node] (some #(selection/selected? scope (:path %)) (:files node)))]
    {:key layer-key
     :label label
     :kind :category
     :prepare (fn [_snapshot] {:color color})
     :recolor (fn [context overrides] (merge context (select-keys (get overrides layer-key) [:color])))
     :color (fn [context node] (when (matches? node) (:color context)))
     :entry (fn [_context node] (when (matches? node) :color))
     :entry-color (fn [context _entry] (:color context))
     :describe (fn [_context node] (when (matches? node) "matches"))
     :legend (fn [context] [(merge {:label label :target [layer-key :color]} (:color context))])}))

(defn- custom-layer
  "A heat layer for {:metric :colors}, a pattern layer for {:patterns :colors}."
  [{layer-key :key :keys [label metric colors patterns]}]
  (if metric
    (let [[low high] (map color-named colors)]
      (heat-layer {:key layer-key :label label :metric metric :low low :high high
                   :log-scale? (or (= :lines metric) (vector? metric)) :low-label "less" :high-label "more"}))
    (pattern-layer {:key layer-key :label label :patterns patterns :color (color-named (first colors))})))

(defn registry [custom-specs]
  (into built-in (map custom-layer) custom-specs))

;; Using layers

(defn prepare
  "{layer-key context}. `overrides` is {layer-key {entry {:day :night}}}."
  ([layers snapshot] (prepare layers snapshot {}))
  ([layers snapshot overrides]
   ;; Layers may share a :prepare, which then runs once.
   (let [prepared (memoize (fn [prepare-context] (prepare-context snapshot)))]
     (into {}
           (map (fn [{layer-key :key prepare-context :prepare recolor :recolor}]
                  (let [context (prepared prepare-context)]
                    [layer-key (if (and recolor (seq overrides)) (recolor context overrides) context)])))
           layers))))

(defn default-keys
  "Folder and dependents, and language once a tenth of the pages are
  outside the most common one."
  [snapshot]
  (let [counts (vals (frequencies (map page/language-of (vals (:namespaces snapshot)))))
        page-count (reduce + 0 counts)
        other-pages (- page-count (reduce max 0 counts))
        least-other-share 0.1]
    (if (and (pos? other-pages) (>= other-pages (* least-other-share page-count)))
      [:language :folder :dependents]
      [:folder :dependents])))

(defn layer-color [{:keys [color]} context node]
  (color context node))

(defn colored-alone? [layers enabled]
  (boolean (some #(and (:alone? %) (contains? enabled (:key %))) layers)))

(defn coloring-keys [layers enabled]
  (if (colored-alone? layers enabled)
    (into #{} (comp (filter :alone?) (map :key) (filter enabled)) layers)
    enabled))

(defn- page-color
  "{:day :night}, or nil when no layer colors it."
  [layers contexts coloring node]
  (when-not (:ignored? node)
    (blend-themes (keep (fn [{layer-key :key :keys [weight] :as layer}]
                          (when (contains? coloring layer-key)
                            (some->> (layer-color layer (get contexts layer-key) node)
                                     (vector (or weight 1)))))
                        layers))))

(defn color-pages
  "The step, after `before`, whose results are the pages' colors."
  [before layers contexts enabled snapshot]
  (steps/each before [page-color layers contexts (coloring-keys layers enabled)]
              (update-vals (:namespaces snapshot) vector)))

(defn folder-hues
  "Leaves out pages shown though ignored, which stay gray."
  [contexts snapshot]
  (let [{:keys [colors folders]} (:folder contexts)]
    (into {}
          (keep (fn [[id node]]
                  (when-not (:ignored? node)
                    (when-let [day (:day (get colors (get folders id)))] [id (nth day 2)]))))
          (:namespaces snapshot))))

(defn cloud-tint
  ":strong while Folder is the only layer, :slight with others, nil when
  turned off."
  [active-layers tint-clouds?]
  (cond
    (not tint-clouds?) nil
    (= #{:folder} (set active-layers)) :strong
    :else :slight))

(defn breakdown
  "[{:key :label :color :description :target}], for the inspector."
  [layers contexts enabled node]
  (for [{layer-key :key :keys [label describe entry] :as layer} layers
        :when (contains? enabled layer-key)]
    (let [context (get contexts layer-key)
          chosen-entry (when entry (entry context node))]
      (cond-> {:key layer-key
               :label label
               :color (layer-color layer context node)
               :description (describe context node)}
        (some? chosen-entry) (assoc :target [layer-key chosen-entry])))))

(defn target-color [layers contexts [layer-key entry]]
  (when-let [entry-color (some #(when (= layer-key (:key %)) (:entry-color %)) layers)]
    (entry-color (get contexts layer-key) entry)))
