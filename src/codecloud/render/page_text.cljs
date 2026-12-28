(ns codecloud.render.page-text
  "Text on near pages, in tiles as sharp as the screen needs, with the name
  band and the large name of the names-only view."
  (:require ["three" :as three]
            [codecloud.presentation.page :as page]
            [codecloud.render.planes :as planes]
            [codecloud.render.text :as text]))

(def ^:private tile-levels
  "Canvas pixels per line. A tile takes the smallest that is sharp enough."
  [8 12 18 26 38 52])

(defn time-left?
  "Counts only what runs through `building`."
  [{:keys [build-spent build-budget]}]
  (< @build-spent build-budget))

(defn building
  "Runs `build`, and counts its time against the frame's budget."
  [{:keys [build-spent]} build]
  (let [started (js/performance.now)
        built (build)]
    (vswap! build-spent + (- (js/performance.now) started))
    built))

(defn tile-level
  "Exactly the size on screen for pages that stand still."
  [pixels-per-unit {:keys [device-pixel-ratio still?]}]
  (let [needed (* pixels-per-unit device-pixel-ratio)]
    (if still?
      (js/Math.round needed)
      (or (first (filter #(>= % needed) tile-levels)) (peek tile-levels)))))

(defn- flat-mesh [^js texture]
  (let [^js material (three/MeshBasicMaterial. #js {:map texture
                                                    :transparent true
                                                    :depthWrite false
                                                    :opacity 0})
        ^js mesh (three/Mesh. planes/unit-plane material)]
    (set! (.-renderOrder mesh) 2)
    mesh))

(defn- dispose-flat-mesh! [^js mesh]
  (when mesh
    (when-let [^js parent (.-parent mesh)] (.remove parent mesh))
    (let [^js material (.-material mesh)]
      (when-let [^js texture (.-map material)] (.dispose texture))
      (.dispose material))))

(defn dispose-text! [page-object]
  (doseq [{:keys [mesh]} (vals (:tiles page-object))]
    (dispose-flat-mesh! mesh))
  (dispose-flat-mesh! (get-in page-object [:title :mesh]))
  (assoc page-object :tiles {} :title nil :text-share 0.0))

(defn dispose-name! [page-object]
  (dispose-flat-mesh! (get-in page-object [:name :mesh]))
  (assoc page-object :name nil))

(defn- tile-span [{:keys [rows row-count column-width] :as geometry} column tile-index]
  (let [first-row (* tile-index text/tile-lines)
        first-line (+ (* column rows) first-row)
        end-line (min (+ first-line text/tile-lines) (* (inc column) rows) row-count)
        left (page/column-left geometry column)
        top (- (page/code-top geometry) first-row)]
    {:first-line first-line
     :end-line end-line
     :left left
     :center-y (- top (* 0.5 (- end-line first-line)))
     :width column-width
     :height (- end-line first-line)}))

(defn- wanted-tiles
  "[[column chunk]] on screen, with a margin."
  [{:keys [visual screen-x screen-y pixels-per-unit]} {:keys [viewport]}]
  (let [{:keys [columns rows] :as geometry} (:geometry visual)
        {:keys [width height]} viewport
        margin (* 0.2 height)]
    (into #{}
          (for [column (range columns)
                tile-index (range (js/Math.ceil (/ rows text/tile-lines)))
                :let [{:keys [center-y first-line end-line] tile-left :left tile-width :width tile-height :height}
                      (tile-span geometry column tile-index)
                      left (+ screen-x (* pixels-per-unit tile-left))
                      right (+ left (* pixels-per-unit tile-width))
                      top (- screen-y (* pixels-per-unit (+ center-y (* 0.5 tile-height))))
                      bottom (- screen-y (* pixels-per-unit (- center-y (* 0.5 tile-height))))]
                :when (and (< first-line end-line)
                           (< left (+ width margin)) (> right (- margin))
                           (< top (+ height margin)) (> bottom (- margin)))]
            [column tile-index]))))

(defn sync-tiles
  "Draws new tiles while the frame has time. `lines` has one for each row."
  [page-object lines level frame]
  (let [{:keys [tiles overlay visual]} page-object
        {:keys [theme-name editor-font code-colors still?]} frame
        geometry (:geometry visual)
        wanted (wanted-tiles page-object frame)
        ;; A tile stays while it is about as sharp as the screen needs, and
        ;; its lines, sky, colors, font, and page shape are the same, so an
        ;; edit only redraws the tiles it touches. A kept tile takes the
        ;; newest lines, so later frames can compare by identity.
        content-of (fn [[column tile-index]]
                     (let [{:keys [first-line end-line]} (tile-span geometry column tile-index)]
                       (subvec lines (min first-line (count lines)) (min end-line (count lines)))))
        current? (fn [tile tile-key]
                   (and (if still? (= (:level tile) level) (<= (* 0.9 level) (:level tile) (* 2.5 level)))
                        (= (:theme tile) theme-name)
                        (= (:colors tile) code-colors)
                        (= (:font tile) editor-font)
                        (= (:shape-key tile) (:shape-key geometry))
                        (or (identical? (:lines tile) lines)
                            (= (:content tile) (content-of tile-key)))))
        kept (reduce-kv (fn [kept tile-key tile]
                          (if (contains? wanted tile-key)
                            (assoc kept tile-key tile)
                            (do (dispose-flat-mesh! (:mesh tile)) kept)))
                        {}
                        tiles)
        [refreshed ready?]
        (reduce (fn [[all-tiles ready?] [column tile-index :as tile-key]]
                  (let [existing (get all-tiles tile-key)]
                    (cond
                      (and existing (current? existing tile-key))
                      [(if (identical? (:lines existing) lines) all-tiles (assoc-in all-tiles [tile-key :lines] lines)) ready?]

                      (not (time-left? frame))
                      [all-tiles false]

                      :else
                      (let [{:keys [first-line end-line left center-y width height]}
                            (tile-span geometry column tile-index)
                            {:keys [texture]} (building frame
                                                        #(text/tile-texture editor-font geometry lines first-line end-line
                                                                            level code-colors theme-name))
                            ^js mesh (flat-mesh texture)
                            ;; The canvas is a whole number of pixels wide.
                            ;; Squeezing it by part of one would blur it.
                            drawn-width (/ (.. texture -image -width) level)
                            width (if (< (js/Math.abs (- drawn-width width)) (/ 2 level)) drawn-width width)]
                        (when existing (dispose-flat-mesh! (:mesh existing)))
                        (.set (.-position mesh) (+ left (* 0.5 width)) center-y 0)
                        (.set (.-scale mesh) width height 1)
                        (.add ^js overlay mesh)
                        [(assoc all-tiles tile-key {:mesh mesh :level level :theme theme-name :colors code-colors
                                                    :lines lines :content (content-of tile-key)
                                                    :font editor-font :shape-key (:shape-key geometry)})
                         ready?]))))
                [kept true]
                (sort wanted))]
    (assoc page-object :tiles refreshed :text-ready? ready?)))

(defn sync-title [page-object level {:keys [theme-name editor-font] :as frame}]
  (let [{:keys [visual title overlay]} page-object
        label (select-keys visual [:rank :tag :prefix :leaf :dirty?])
        title-key [label level theme-name editor-font (select-keys (:geometry visual) [:width :height])]]
    (if (or (= title-key (:key title)) (not (time-left? frame)))
      page-object
      (let [{:keys [texture aspect]} (building frame #(text/title-texture editor-font label level theme-name))
            ^js mesh (flat-mesh texture)
            {:keys [width]} (:geometry visual)
            text-height (/ (.. texture -image -height) level)
            natural-width (* aspect text-height)
            fitted-width (min natural-width (- width (* 2 page/padding)))
            fitted-height (* text-height (/ fitted-width natural-width))
            ;; On a whole pixel above the code.
            bottom (/ (js/Math.round (* level 0.5 (- page/header-height fitted-height))) level)]
        (dispose-flat-mesh! (:mesh title))
        (.set (.-position mesh)
              (+ (- (/ width 2)) page/padding (* 0.5 fitted-width))
              (+ (page/code-top (:geometry visual)) bottom (* 0.5 fitted-height))
              0)
        (.set (.-scale mesh) fitted-width fitted-height 1)
        (.add ^js overlay mesh)
        (assoc page-object :title {:mesh mesh :key title-key})))))

(defn sync-name [page-object {:keys [theme-name editor-font] :as frame}]
  (let [{:keys [visual overlay] large-name :name} page-object
        label (select-keys visual [:rank :tag :prefix :leaf])
        name-key [label theme-name editor-font]]
    (if (or (= name-key (:key large-name)) (and large-name (not (time-left? frame))))
      page-object
      (let [{:keys [texture aspect]} (building frame #(text/name-texture editor-font label theme-name))
            ^js mesh (flat-mesh texture)]
        (dispose-flat-mesh! (:mesh large-name))
        (.add ^js overlay mesh)
        (assoc page-object :name {:mesh mesh :key name-key :aspect aspect})))))

(defn- set-material-opacity! [^js mesh opacity]
  (let [least-visible 0.003]
    (when mesh
      (set! (.-opacity ^js (.-material mesh)) opacity)
      (set! (.-visible mesh) (> opacity least-visible)))))

(defn set-text-opacity! [{:keys [tiles title text-share] large-name :name} opacity pill]
  (let [text-opacity (* text-share (min 1 (* 1.15 opacity)))]
    (doseq [{:keys [mesh]} (vals tiles)]
      (set-material-opacity! mesh text-opacity))
    (set-material-opacity! (:mesh title) text-opacity))
  (when-let [^js name-mesh (:mesh large-name)]
    (if pill
      (do (.set (.-position name-mesh) 0 0 0)
          (.set (.-scale name-mesh) (:text-width pill) (:text-height pill) 1)
          (set-material-opacity! name-mesh (min 1 (* 1.3 opacity))))
      (set-material-opacity! name-mesh 0))))
