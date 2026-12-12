(ns codecloud.render.pages
  "Pages as three.js objects facing the camera, each a glass body whose
  shader draws a minimap of the code, carrying real text once it can be
  read."
  (:require ["three" :as three]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.opacity :as opacity]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.lru :as lru]
            [codecloud.render.minimap :as minimap]
            [codecloud.render.page-text :as page-text]
            [codecloud.render.planes :as planes]
            [codecloud.render.shaders :as shaders]
            [codecloud.render.text :as text]))

(defn create-layer
  "Every page by namespace id, with highlighted lines cached for the pages
  being read and the uniforms all pages share."
  [^js scene]
  (let [^js root (three/Object3D.)]
    (.add scene root)
    {:root root
     :pages (atom {})
     :changed? (atom true)
     :building? (atom false)
     :version (atom 0)
     :highlighted (lru/create)
     :shared {:syntax-colors #js {:value (into-array (repeatedly (count highlight/minimap-kinds) #(three/Vector3.)))}
              :ink-color #js {:value (three/Vector3.)}
              :mark-colors #js {:value (into-array (repeatedly (count line-marks/kinds) #(three/Vector3.)))}
              :mark-strengths #js {:value (three/Vector3.)}
              :empty-texture (minimap/empty-texture)}}))

;; Source text

(defn- host-colored-tokens
  "Token lines of `file`, in the host's colors where it gave them."
  [{:keys [text language syntax-tokens semantic-tokens]}]
  (cond-> (text/tokenize-source (or language :plain) (or text ""))
    syntax-tokens (editor-features/with-syntax-kinds syntax-tokens)
    semantic-tokens (editor-features/with-semantic-kinds semantic-tokens)))

(defn- marked-lines
  "The panel lines of a file with its :base-text, the text it had at the
  last commit, as `view` shows it, each with its change marks."
  [{:keys [language base-text]} token-lines depths family view]
  (let [old-token-lines (if (= :current view) [] (text/tokenize-source (or language :plain) base-text))
        old-depths (highlight/line-bracket-depths old-token-lines)
        rows (line-marks/rows (source/split-lines base-text) (mapv #(apply str (map second %)) token-lines) view)]
    (map (fn [{:keys [side index number] :as row}]
           (merge {:tokens (case side
                             :old (get old-token-lines index [])
                             :new (get token-lines index [])
                             [])
                   :number number
                   :bracket-depth (case side
                                    :old (get old-depths index 0)
                                    :new (get depths index 0)
                                    0)
                   :family family}
                  (select-keys row line-marks/mark-keys)))
         rows)))

(defn panel-lines
  "Every line a page shows as {:tokens :number :bracket-depth :family},
  with an unnumbered comment naming each file of a page of several. A
  file with its :base-text from the last commit shows as `view`, one of
  line-marks/views, its rows carrying their change marks; past :current,
  the committed text is lexed by the built-in lexicons."
  ([files] (panel-lines files host-colored-tokens :current))
  ([files tokens-of] (panel-lines files tokens-of :current))
  ([files tokens-of view]
   (let [several? (> (count files) 1)]
     (into []
           (mapcat (fn [{:keys [path language base-text] :as file}]
                     (let [language-id (or language :plain)
                           comment-start (or (:line-comment (catalog/language language-id)) "//")
                           family (catalog/language-family language-id)
                           token-lines (tokens-of file)
                           depths (highlight/line-bracket-depths token-lines)]
                       (concat (when several? [{:tokens [[:comment (str comment-start " " path)]]
                                                :number nil :bracket-depth 0 :family family}])
                               (if base-text
                                 (marked-lines file token-lines depths family view)
                                 (map (fn [number tokens depth]
                                        {:tokens tokens :number number :bracket-depth depth :family family})
                                      (iterate inc 1)
                                      token-lines
                                      depths))))))
           files))))

(defn- highlighted-lines
  "Highlighted panel lines of a source, those it carries, as a page being
  edited does, or else those cached by its key, and apart once the host's
  tokens color it."
  [{:keys [highlighted]} {:keys [source-key files lines]}]
  (let [capacity 48
        host-colored? (some #(or (:syntax-tokens %) (:semantic-tokens %)) files)
        cache-key (if host-colored?
                    [source-key (mapv (juxt #(count (:syntax-tokens %)) #(count (:semantic-tokens %))) files)]
                    source-key)]
    (or lines
        (lru/recall highlighted cache-key)
        (lru/remember! highlighted cache-key (panel-lines files) capacity))))

(defn- with-drawn-rows
  "The page holding, as :drawn-rows, the lines it draws for `source`, one
  for each of its rows: its highlighted lines cut where its geometry wraps
  them, cut again only when the lines or the wrapping change."
  [page-object layer source]
  (if-not source
    page-object
    (let [lines (highlighted-lines layer source)
          page-geometry (get-in page-object [:visual :geometry])
          {cached-lines :lines cached-shape :shape-key} (:drawn-rows page-object)]
      (if (and (identical? lines cached-lines) (= (:shape-key page-geometry) cached-shape))
        page-object
        (assoc page-object :drawn-rows {:lines lines
                                        :shape-key (:shape-key page-geometry)
                                        :rows (highlight/row-lines page-geometry lines)})))))

(defn- minimap-key
  "What a page's minimap is drawn from: its source's key and its shape."
  [page-object source]
  [(:source-key source) (get-in page-object [:visual :geometry :shape-key])])

(defn- minimap-due?
  "True when the page's minimap is missing or drawn from another source or
  shape than `source` gives. While edited text shows, the minimap waits,
  since typing would rebuild it at every key."
  [page-object source]
  (let [text-showing 0.5]
    (not (or (= (minimap-key page-object source) (:minimap-key page-object))
             (and (:lines source) (:minimap page-object) (> (:text-share page-object) text-showing))))))

(defn- with-minimap
  "The page with a minimap of its source, a row of the table for each row
  it draws, rebuilt when minimap-due?."
  [page-object source]
  (if (minimap-due? page-object source)
    (let [{:keys [row-count code-characters]} (get-in page-object [:visual :geometry])]
      (some-> (:minimap page-object) minimap/release!)
      (assoc page-object
             :minimap (minimap/table (get-in page-object [:drawn-rows :rows]) row-count code-characters)
             :minimap-key (minimap-key page-object source)))
    page-object))

;; Building pages

(defn- page-material [{:keys [syntax-colors ink-color mark-colors mark-strengths empty-texture]}]
  (three/ShaderMaterial.
   #js {:vertexShader shaders/page-vertex
        :fragmentShader shaders/page-fragment
        :transparent true
        :depthWrite false
        :depthTest false
        :uniforms #js {:size #js {:value (three/Vector2. 1 1)}
                       :panelColor #js {:value (three/Vector3. 1 1 1)}
                       :accentColor #js {:value (three/Vector3. 0.5 0.5 0.5)}
                       :inkColor ink-color
                       :markColors mark-colors
                       :markStrengths mark-strengths
                       :opacity #js {:value 0.0}
                       :headerHeight #js {:value page/header-height}
                       :padding #js {:value page/padding}
                       :columnWidth #js {:value 1.0}
                       :columnGap #js {:value page/column-gap}
                       :gutterWidth #js {:value 1.0}
                       :characterWidth #js {:value 0.5}
                       :rows #js {:value 1.0}
                       :columns #js {:value 1.0}
                       :lineCount #js {:value 1.0}
                       :codeCharacters #js {:value 80.0}
                       :minimap #js {:value empty-texture}
                       :minimapSize #js {:value (three/Vector2. 1 1)}
                       :minimapOpacity #js {:value 1.0}
                       :hasMinimap #js {:value 0.0}
                       :syntaxColors syntax-colors
                       :highlight #js {:value 0.0}
                       :pulse #js {:value 0.0}
                       :pill #js {:value 0.0}
                       :cornerRadius #js {:value 1.2}
                       :borderWidth #js {:value 0.32}
                       :borderPixels #js {:value 1.5}}}))

(defn- create-page [id visual shared]
  (let [^js group (three/Object3D.)
        ^js body (three/Mesh. planes/unit-plane (page-material shared))
        ^js overlay (three/Object3D.)]
    (set! (.-renderOrder body) 2)
    (set! (.-frustumCulled body) false)
    ;; Text sits a hair in front of the glass.
    (set! (.. overlay -position -z) 0.02)
    (.add group body)
    (.add group overlay)
    {:id id
     :group group
     :body body
     :overlay overlay
     :visual visual
     :colors (palette/page-rgb (:color-spec visual))
     :appearance 0.0
     :leaving? false
     :offset [0 0 0]
     :text-share 0.0
     :tiles {}}))

(defn- dispose-page! [page-object]
  (page-text/dispose-text! page-object)
  (page-text/dispose-name! page-object)
  (some-> (:minimap page-object) minimap/release!)
  (when-let [^js parent (.-parent ^js (:group page-object))]
    (.remove parent (:group page-object)))
  (.dispose ^js (.-material ^js (:body page-object))))

(defn sync-pages!
  "Matches the layer to `visuals`, fading new pages in and missing ones
  out, and giving recolored ones their new colors."
  [{:keys [root pages shared]} visuals]
  (let [updated (reduce-kv (fn [by-id id visual]
                             (if-let [existing (get by-id id)]
                               (assoc by-id id (cond-> (assoc existing :visual visual :leaving? false)
                                                 (not= (:color-spec (:visual existing)) (:color-spec visual))
                                                 (assoc :colors (palette/page-rgb (:color-spec visual)))))
                               (let [created (create-page id visual shared)]
                                 (.add ^js root (:group created))
                                 (assoc by-id id created))))
                           @pages
                           visuals)]
    (reset! pages (reduce-kv (fn [by-id id page-object]
                               (if (contains? visuals id)
                                 by-id
                                 (assoc by-id id (assoc page-object :leaving? true))))
                             updated
                             updated))))

;; Measuring pages each frame

(defn- approach
  "`current` eased toward `target`, landing on it once too close to see, so
  a page at rest stops changing."
  [current target rate elapsed]
  (let [unseen-gap 1e-6
        gap (- target current)]
    (if (< (js/Math.abs gap) unseen-gap)
      target
      (+ current (* gap (- 1 (js/Math.exp (- (* rate elapsed)))))))))

(defn- approach-vector [current target rate elapsed]
  (if (= current target)
    current
    (mapv (fn [current-part target-part] (approach current-part target-part rate elapsed)) current target)))

(defn- add-vectors [[first-x first-y first-z] [second-x second-y second-z]]
  [(+ first-x second-x) (+ first-y second-y) (+ first-z second-z)])

(defn pill-size
  "Size of a page drawn as its name in the names-only view, growing with
  the page."
  [{:keys [radius]} name-aspect]
  (let [name-height (max 2.2 (min 60 (* 0.2 radius)))
        text-height (* 1.4 name-height)]
    {:name-height name-height
     :text-width (* name-aspect text-height)
     :text-height text-height
     :width (+ (* name-aspect text-height) (* 1.3 name-height))
     :height (* 1.75 name-height)}))

(defn shape
  "{:width :height} a page covers in the current display mode."
  [page-object display-mode]
  (let [geometry (get-in page-object [:visual :geometry])]
    (if (and (= :names display-mode) (:name page-object))
      (pill-size geometry (get-in page-object [:name :aspect]))
      geometry)))

(defn- glide
  "Where a page stands this frame, gliding toward `destination`, or there
  at once without an earlier place or with reduced motion."
  [current destination elapsed motion]
  (let [glide-rate 6]
    (if (and current destination (pos? motion))
      (approach-vector current destination glide-rate elapsed)
      (or destination current))))

(defonce ^:private projection-scratch (three/Vector3.))

(defn- grown-shift
  "Page-local [x y] that keeps a page's top left corner where it was
  before an edit reshaped it, half of its growth right and down."
  [{:keys [geometry base-size]}]
  (if-let [[base-width base-height] base-size]
    [(* 0.5 (- (:width geometry) base-width)) (* -0.5 (- (:height geometry) base-height))]
    [0 0]))

(defn- page-shift
  "Page-local [x y] from a page's layout anchor to its center, its place
  in a row of paired pages, which already holds an edited page's corner,
  or else the shift holding the corner while an edit reshapes the page."
  [visual]
  (or (:pair-shift visual) (grown-shift visual)))

(defn- local-to-world [[local-x local-y] ^js right ^js up]
  [(+ (* local-x (.-x right)) (* local-y (.-x up)))
   (+ (* local-x (.-y right)) (* local-y (.-y up)))
   (+ (* local-x (.-z right)) (* local-y (.-z up)))])

(defn- measure-page
  "A frame's first pass: eases the page's fade and position, places it, and
  measures it on screen. A page reshaped by an edit, or by showing its
  committed text or ceasing to, keeps its top left corner, and a page in
  the grid stands where its cell puts it."
  [page-object {:keys [^js camera ^js forward ^js right ^js up positions offset-of carried-id elapsed motion viewport
                       field-of-view display-mode pinned grid-area]}]
  (let [{:keys [id leaving? visual]} page-object
        fade-rate 3.5
        offset-rate 4.5
        nearest-depth 0.05
        appearance (approach (:appearance page-object) (if leaving? 0 1) fade-rate elapsed)
        layout-position (glide (:layout-position page-object) (get positions id) elapsed motion)
        anchor (or layout-position [0 0 0])
        wanted-offset (offset-of id anchor)
        local-shift (page-shift visual)
        previous-shift (:local-shift page-object [0 0])
        holds-corner? (or (:edited? visual) (:committed? visual) (:was-committed? page-object))
        settling-offset (if (and (not= local-shift previous-shift) (not holds-corner?))
                          (add-vectors (:offset page-object)
                                       (local-to-world (mapv - previous-shift local-shift) right up))
                          (:offset page-object))
        offset (if (= id carried-id)
                 wanted-offset
                 (approach-vector settling-offset wanted-offset offset-rate elapsed))
        pinned-place (get pinned id)
        [x y z] (or (:center pinned-place)
                    (add-vectors (add-vectors anchor offset) (local-to-world local-shift right up)))
        ^js group (:group page-object)
        _ (.set (.-position group) x y z)
        _ (.copy (.-quaternion group) (.-quaternion camera))
        ^js camera-position (.-position camera)
        depth (+ (* (- x (.-x camera-position)) (.-x forward))
                 (* (- y (.-y camera-position)) (.-y forward))
                 (* (- z (.-z camera-position)) (.-z forward)))
        {:keys [width height]} viewport
        pixels-per-unit (if (> depth nearest-depth) (zoom/pixels-per-unit depth field-of-view height) 0)
        ^js projected (.project (.set ^js projection-scratch x y z) camera)
        screen-x (* (+ 1 (.-x projected)) 0.5 width)
        screen-y (* (- 1 (.-y projected)) 0.5 height)
        {page-width :width page-height :height} (shape page-object display-mode)
        half-width-pixels (* 0.5 page-width pixels-per-unit)
        half-height-pixels (* 0.5 page-height pixels-per-unit)]
    (-> (transient page-object)
        (assoc! :appearance appearance)
        (assoc! :offset offset)
        (assoc! :local-shift local-shift)
        (assoc! :was-committed? (:committed? visual))
        (assoc! :layout-position layout-position)
        (assoc! :position [x y z])
        (assoc! :depth depth)
        (assoc! :pixels-per-unit pixels-per-unit)
        (assoc! :screen-x screen-x)
        (assoc! :screen-y screen-y)
        (assoc! :half-width-pixels half-width-pixels)
        (assoc! :half-height-pixels half-height-pixels)
        (assoc! :clip (:clip pinned-place))
        (assoc! :covered (when-not pinned-place grid-area))
        (assoc! :on-screen? (and (> depth nearest-depth)
                                 (< (- screen-x half-width-pixels) width)
                                 (> (+ screen-x half-width-pixels) 0)
                                 (< (- screen-y half-height-pixels) height)
                                 (> (+ screen-y half-height-pixels) 0)))
        persistent!)))

;; Drawing pages each frame

(defn- with-text
  "The page with its text tiles and name band, drawn while the frame has
  time, eased in once ready and dropped once faded out."
  [page-object source wants-text? {:keys [device-pixel-ratio elapsed] :as frame}]
  (let [text-rate 6
        faded 0.01
        drawn (if (and wants-text? source (page-text/time-left? frame))
                (let [level (page-text/tile-level (:pixels-per-unit page-object) device-pixel-ratio)]
                  (-> page-object
                      (page-text/sync-tiles (get-in page-object [:drawn-rows :rows]) level frame)
                      (page-text/sync-title level frame)))
                page-object)
        text-share (approach (:text-share drawn) (if (and wants-text? (:text-ready? drawn)) 1 0) text-rate elapsed)]
    (if (and (not wants-text?) (< text-share faded) (or (seq (:tiles drawn)) (:title drawn)))
      (page-text/dispose-text! drawn)
      (assoc drawn :text-share text-share))))

(defn- set-geometry-uniforms!
  "Shader values that follow the layout of the page's code."
  [^js uniforms {:keys [column-width gutter-characters character-width rows columns row-count code-characters]}]
  (set! (.-value (.-columnWidth uniforms)) column-width)
  (set! (.-value (.-gutterWidth uniforms)) (* gutter-characters character-width))
  (set! (.-value (.-characterWidth uniforms)) character-width)
  (set! (.-value (.-rows uniforms)) rows)
  (set! (.-value (.-columns uniforms)) columns)
  ;; The shader counts rows, a wrapped line taking several.
  (set! (.-value (.-lineCount uniforms)) row-count)
  (set! (.-value (.-codeCharacters uniforms)) code-characters))

(defn- set-look-uniforms!
  "Sets the shader values that change each frame, the size, colors,
  opacity, minimap, hover, a cycle's pulse, and the names-only pill."
  [^js uniforms {:keys [id visual minimap text-share]} {:keys [width height]} {:keys [panel accent opacity pill]}
   {:keys [motion hovered-id] clock :time}]
  (let [pulse-rate 2.4]
    (.set (.-value (.-size uniforms)) width height)
    (.set (.-value (.-panelColor uniforms)) (nth panel 0) (nth panel 1) (nth panel 2))
    (.set (.-value (.-accentColor uniforms)) (nth accent 0) (nth accent 1) (nth accent 2))
    (set! (.-value (.-opacity uniforms)) opacity)
    (set! (.-value (.-hasMinimap uniforms)) (if minimap 1.0 0.0))
    (when minimap
      (set! (.-value (.-minimap uniforms)) (:texture minimap))
      (.set (.-value (.-minimapSize uniforms)) (nth (:size minimap) 0) (nth (:size minimap) 1)))
    (set! (.-value (.-minimapOpacity uniforms)) (- 1 text-share))
    (set! (.-value (.-highlight uniforms)) (if (= id hovered-id) 1.0 0.0))
    (set! (.-value (.-pulse uniforms)) (if (:cyclic? visual)
                                         (* motion (+ 0.5 (* 0.5 (js/Math.sin (* pulse-rate clock)))))
                                         0.0))
    (set! (.-value (.-pill uniforms)) (if pill 1.0 0.0))
    (set! (.-value (.-cornerRadius uniforms)) (if pill (* 0.5 (:height pill)) 1.2))
    ;; The frame is at least a pixel and a half wide however far the page
    ;; is, and a parse error's at least three, so a broken file reads from
    ;; afar without a heavy frame up close.
    (set! (.-value (.-borderWidth uniforms)) (cond pill 0.12 (:parse-error? visual) 0.45 :else 0.32))
    (set! (.-value (.-borderPixels uniforms)) (if (:parse-error? visual) 3.0 1.5))))

(defn- visibly-different?
  "True when a page drawn as `drawn` looks different from `before`: moved or
  resized by a tenth of a pixel at `pixels-per-unit`, or faded or recolored
  visibly. Each is [position opacity text-share accent width height]."
  [before drawn pixels-per-unit]
  (or (nil? before)
      (let [least-pixels 0.1
            least-shade 0.002
            [position opacity text-share accent width height] drawn
            [before-position before-opacity before-text-share before-accent before-width before-height] before
            gap (fn [this that] (js/Math.abs (- this that)))
            largest-gap (fn [these those]
                          (reduce-kv (fn [largest index this] (max largest (gap this (nth those index)))) 0 these))]
        (or (> (* pixels-per-unit (max (largest-gap position before-position)
                                       (gap width before-width)
                                       (gap height before-height)))
               least-pixels)
            (> (max (gap opacity before-opacity) (gap text-share before-text-share)) least-shade)
            (> (largest-gap accent before-accent) least-shade)))))

(defn- apply-page!
  "A frame's second pass: decides what the page shows at its size, builds
  that while time allows, and draws it. A page asks for its source text only
  to build from it, so built minimaps keep no text."
  [page-object {:keys [ink display-mode source-of source-key-of wanted-sources pages-changed waiting-builds] :as frame} layer]
  (let [{:keys [id visual pixels-per-unit on-screen? colors]} page-object
        geometry (:geometry visual)
        names? (= :names display-mode)
        {:keys [opacity see-through?]} (if (:clip page-object)
                                         {:opacity 1 :see-through? false}
                                         (opacity/page-opacity page-object frame))
        ;; A minimap shows once a page is a few lines tall on screen, and
        ;; text once a line is a few pixels tall.
        least-minimap-pixels 14
        least-text-pixels-per-line 4.5
        least-text-opacity 0.05
        least-visible 0.003
        page-pixels (* (:height geometry) pixels-per-unit)
        wants-minimap? (and (not names?) on-screen? (>= page-pixels least-minimap-pixels))
        wants-text? (and (not names?) on-screen?
                         (>= pixels-per-unit least-text-pixels-per-line)
                         (> opacity least-text-opacity))
        minimap-stale? (fn [] (not= (:minimap-key page-object) (minimap-key page-object {:source-key (source-key-of id)})))
        needs-source? (or wants-text? (and wants-minimap? (minimap-stale?)))
        source (when needs-source? (source-of id))
        rowed (with-drawn-rows page-object layer source)
        shown (-> (if (and wants-minimap? source (page-text/time-left? frame))
                    (page-text/building frame #(with-minimap rowed source))
                    rowed)
                  (with-text source wants-text? frame)
                  (cond-> names? (page-text/sync-name frame)))
        pill (when (and names? (:name shown)) (pill-size geometry (get-in shown [:name :aspect])))
        accent (palette/mix-rgb (get-in colors [:day :accent]) (get-in colors [:night :accent]) ink)
        ^js body (:body shown)
        ^js uniforms (.-uniforms ^js (.-material body))
        size (shape shown display-mode)
        drawn [(:position page-object) opacity (:text-share shown) accent (:width size) (:height size)]]
    (when (and needs-source? (nil? source))
      (vswap! wanted-sources conj [id page-pixels]))
    ;; A page still moving, fading, or drawing its text keeps the frames
    ;; coming. Minimaps waiting to be drawn come at a calmer pace, since
    ;; a large cloud opening has many.
    (let [text-due? (and source wants-text? (not (:text-ready? shown)))]
      (when (or text-due? (and source wants-minimap? (minimap-due? shown source)))
        (vswap! waiting-builds inc))
      (when (or text-due? (visibly-different? (:drawn page-object) drawn pixels-per-unit))
        (vreset! pages-changed true)))
    (set! (.-visible body) (> opacity least-visible))
    ;; A body off screen is never drawn, so it takes its size and look
    ;; once it shows, which spares a large cloud most of this work.
    (when on-screen?
      (.set (.-scale body) (:width size) (:height size) 1)
      (when-not (identical? geometry (:uniform-geometry page-object))
        (set-geometry-uniforms! uniforms geometry))
      (set-look-uniforms! uniforms shown size
                          {:panel (palette/mix-rgb (get-in colors [:day :panel]) (get-in colors [:night :panel]) ink)
                           :accent accent :opacity opacity :pill pill}
                          frame)
      (page-text/set-text-opacity! shown opacity pill))
    (assoc shown :opacity opacity :accent accent :see-through? see-through? :drawn drawn
           :uniform-geometry (if on-screen? geometry (:uniform-geometry page-object)))))

(def ^:private minimap-rgb
  "Day and night RGB of each minimap token kind, plain text among them,
  in the code colors last asked for."
  (let [last-asked (atom nil)]
    (fn [code-colors]
      (let [[asked table] @last-asked]
        (if (identical? asked code-colors)
          table
          (let [rgb-of (fn [sky token-kind] (color/hex->rgb (:color (code-colors/style code-colors sky token-kind))))
                computed (into {}
                               (map (fn [token-kind]
                                      [token-kind {:day (rgb-of :day token-kind) :night (rgb-of :night token-kind)}]))
                               highlight/minimap-kinds)]
            (reset! last-asked [code-colors computed])
            computed))))))

(def ^:private mark-rgb
  "Day and night RGB of the box behind each kind of changed line, in the
  order line-marks/kinds numbers them."
  (mapv (fn [kind]
          (let [color-key (get line-marks/color-keys kind)]
            {:day (color/oklch->rgb (palette/color-of :day color-key))
             :night (color/oklch->rgb (palette/color-of :night color-key))}))
        line-marks/kinds))

(defn- update-shared-colors!
  "Minimap colors for this moment of the day, shared by every page."
  [{:keys [syntax-colors ink-color mark-colors mark-strengths]} code-colors ink]
  (let [kind-rgb (minimap-rgb code-colors)
        blended (fn [token-kind]
                  (let [{:keys [day] night-rgb :night} (get kind-rgb token-kind)]
                    (palette/mix-rgb day night-rgb ink)))]
    (doseq [[kind-index token-kind] (map-indexed vector highlight/minimap-kinds)]
      (let [[red green blue] (blended token-kind)]
        (.set ^js (aget (.-value syntax-colors) kind-index) red green blue)))
    (let [[red green blue] (blended :text)]
      (.set ^js (.-value ink-color) red green blue))
    (doseq [[kind-index {:keys [day] night-rgb :night}] (map-indexed vector mark-rgb)]
      (let [[red green blue] (palette/mix-rgb day night-rgb ink)]
        (.set ^js (aget (.-value mark-colors) kind-index) red green blue)))
    (let [{day-strengths :day night-strengths :night} line-marks/strengths
          strength-now (fn [strength-key]
                         (let [by-day (get day-strengths strength-key)]
                           (+ by-day (* ink (- (get night-strengths strength-key) by-day)))))]
      (.set ^js (.-value mark-strengths) (strength-now :box) (strength-now :characters) (strength-now :seam)))))

(defn update-pages!
  "Measures and draws every page this frame, spending `:build-budget`
  milliseconds on text and tables. Returns the ids of pages wanting source
  text, largest first, or none while much text waits to draw."
  [{:keys [pages shared changed? building? version] :as layer} frame]
  (let [wanted-sources (volatile! [])
        pages-changed (volatile! false)
        waiting-builds (volatile! 0)
        most-waiting-builds 48
        gone 0.01
        least-holding 0.001
        measured (persistent!
                  (reduce-kv (fn [by-id id page-object]
                               (if (and (:leaving? page-object) (< (:appearance page-object) gone))
                                 (do (dispose-page! page-object)
                                     (vreset! pages-changed true)
                                     by-id)
                                 (assoc! by-id id (measure-page page-object frame))))
                             (transient {})
                             @pages))
        examined (when-let [page-object (get measured (:examined-id frame))]
                   (let [holding (opacity/holding-pivot page-object frame)]
                     (when (> holding least-holding)
                       (assoc page-object :holding holding))))
        frame (assoc frame
                     :build-spent (volatile! 0)
                     :wanted-sources wanted-sources
                     :pages-changed pages-changed
                     :waiting-builds waiting-builds
                     :examined examined)
        ;; Only the order of pages on screen decides which builds first.
        {on-screen true off-screen false} (group-by (comp boolean :on-screen? val) measured)
        largest-on-screen-first (concat (sort-by (comp :half-height-pixels val) > on-screen) off-screen)]
    (update-shared-colors! shared (:code-colors frame) (:ink frame))
    (reset! pages (persistent!
                   (reduce (fn [by-id [id page-object]] (assoc! by-id id (apply-page! page-object frame layer)))
                           (transient {})
                           largest-on-screen-first)))
    (reset! changed? @pages-changed)
    (reset! building? (pos? @waiting-builds))
    (when @pages-changed
      (swap! version inc))
    (if (> @waiting-builds most-waiting-builds)
      []
      (into [] (comp (map first) (distinct)) (sort-by (comp - second) @wanted-sources)))))

(defn changed?
  "True when the last frame moved, faded, or removed any page, or drew its
  text."
  [layer]
  @(:changed? layer))

(defn building?
  "True when, at the last frame, a page still waited to draw its text or
  its minimap."
  [layer]
  @(:building? layer))

(defn version
  "A number that grows each frame any page changes, so what follows the
  pages can tell whether it needs drawing again."
  [layer]
  @(:version layer))

;; Questions about pages

(defn within-cell
  "Screen point [x y] of a page in the grid moved, when needed, at least
  `left-room` pixels inside its cell's left edge and `right-room` inside its
  right. A page in the cloud keeps its point."
  [{:keys [clip]} [x y] left-room right-room]
  (if clip
    [(min (max x (+ (:left clip) left-room)) (- (+ (:left clip) (:width clip)) right-room)) y]
    [x y]))

(defn hidden-at?
  "True when nothing drawn over a page may show at screen point [x y],
  outside its cell for a page in the grid, or under the grid for a page
  in the cloud."
  [{:keys [clip covered]} [x y]]
  (let [inside? (fn [{:keys [left top width height]}]
                  (and (<= left x (+ left width)) (<= top y (+ top height))))]
    (boolean (if clip
               (not (inside? clip))
               (and covered (inside? covered))))))

(defn page-of [{:keys [pages]} id]
  (get @pages id))

(defn all-pages [{:keys [pages]}]
  (vals @pages))

(defn body-meshes
  "[mesh page] for every page solid enough to point at."
  [{:keys [pages]}]
  (let [least-pointable 0.08]
    (for [page-object (vals @pages)
          :when (and (not (:leaving? page-object))
                     (not (:see-through? page-object))
                     (> (:opacity page-object 0) least-pointable))]
      [(:body page-object) page-object])))

(defn local-point
  "Page-local [x y] of a texture coordinate on a page's body."
  [page-object ^js texture-point display-mode]
  (let [{:keys [width height]} (shape page-object display-mode)]
    [(* width (- (.-x texture-point) 0.5)) (* height (- (.-y texture-point) 0.5))]))

(defn line-at-point
  "{:panel-line :origin} of the code under a page-local point, or nil, as
  on a page showing its committed text, whose lines are no longer in its
  files."
  [page-object local]
  (let [{:keys [geometry files committed?]} (:visual page-object)]
    (when-let [panel-line (when-not committed? (page/line-at geometry local))]
      (when-let [origin (page/panel-line-origin files panel-line)]
        {:panel-line panel-line :origin (dissoc origin :heading?)}))))

(defn line-local-point
  "Page-local [x y] of line `line` of `path`, or of the first line when
  the page lacks it."
  [page-object path line]
  (let [{:keys [geometry files]} (:visual page-object)
        panel-line (or (page/origin-panel-line files path line) 0)]
    (page/line-center geometry panel-line)))
