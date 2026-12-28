(ns codecloud.render.pages
  "Pages in the scene: a glass body whose shader draws a minimap, and real
  text once it can be read."
  (:require ["three" :as three]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.runs :as runs]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.easing :as easing]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.opacity :as opacity]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.lru :as lru]
            [codecloud.render.minimap :as minimap]
            [codecloud.render.page-bodies :as page-bodies]
            [codecloud.render.page-text :as page-text]
            [codecloud.render.planes :as planes]
            [codecloud.render.text :as text]))

(defn create-layer [^js scene ^js renderer]
  (let [^js root (three/Object3D.)
        minimaps (minimap/create-table (.. renderer -capabilities -maxTextureSize))
        shared {:syntax-colors #js {:value (into-array (repeatedly (count runs/kinds) #(three/Vector3.)))}
                :ink-color #js {:value (three/Vector3.)}
                :mark-colors #js {:value (into-array (repeatedly (count line-marks/kinds) #(three/Vector3.)))}
                :mark-strengths #js {:value (three/Vector3.)}
                :minimaps minimaps}]
    (.add scene root)
    {:root root
     :pages (atom {})
     :progress (atom {:changed? true :building? false :version 0 :placing 0})
     :highlighted (lru/create)
     :minimaps minimaps
     :bodies (page-bodies/create-layer root shared)
     :shared shared}))

;; Source text

(defn- host-colored-tokens [{:keys [text language syntax-tokens semantic-tokens]}]
  (cond-> (text/tokenize-source (or language :plain) (or text ""))
    syntax-tokens (editor-features/with-syntax-kinds syntax-tokens)
    semantic-tokens (editor-features/with-semantic-kinds semantic-tokens)))

(defn- marked-lines
  "`view` is one of line-marks/views."
  [{:keys [language base-text]} token-lines depths family view]
  (let [old-token-lines (if (= :current view) [] (text/tokenize-source (or language :plain) base-text))
        colored-sides {:old (highlight/colored old-token-lines) :new {:token-lines token-lines :depths depths}}]
    (map #(highlight/marked-line % colored-sides family)
         (line-marks/rows (source/split-lines base-text) (mapv #(apply str (map second %)) token-lines) view))))

(defn- heading-tokens [{:keys [path language]}]
  [[:comment (str (or (:line-comment (catalog/language (or language :plain))) "//") " " path)]])

(defn panel-lines
  "[{:tokens :number :bracket-depth :family}], with a comment naming each
  file when there are several. A file with a :base-text also gets change
  marks. The committed text only has the built-in colors."
  ([files] (panel-lines files host-colored-tokens :current))
  ([files tokens-of] (panel-lines files tokens-of :current))
  ([files tokens-of view]
   (let [several? (> (count files) 1)]
     (into []
           (mapcat (fn [{:keys [language base-text] :as file}]
                     (let [language-id (or language :plain)
                           family (catalog/language-family language-id)
                           token-lines (tokens-of file)
                           depths (highlight/line-bracket-depths token-lines)]
                       (concat (when several? [{:tokens (heading-tokens file)
                                                :number nil :bracket-depth 0 :family family}])
                               (if base-text
                                 (marked-lines file token-lines depths family view)
                                 (map (fn [number tokens depth]
                                        {:tokens tokens :number number :bracket-depth depth :family family})
                                      (iterate inc 1)
                                      token-lines
                                      depths))))))
           files))))

(defn- highlighting-key
  "Changes when the host's tokens arrive."
  [{:keys [source-key files]}]
  (if (some #(or (:syntax-tokens %) (:semantic-tokens %)) files)
    [source-key (mapv (juxt #(count (:syntax-tokens %)) #(count (:semantic-tokens %))) files)]
    source-key))

(defn- highlighted-lines [{:keys [highlighted]} {:keys [files lines] :as source}]
  (let [capacity 48
        cache-key (highlighting-key source)]
    (or lines
        (lru/recall highlighted cache-key)
        (lru/remember! highlighted cache-key (panel-lines files) capacity))))

(defn- rows-current?
  "Each page knows this itself, since a cloud shows more pages than the
  cache holds."
  [{:keys [drawn-rows visual]} {:keys [lines] :as source}]
  (and (= (:shape-key drawn-rows) (get-in visual [:geometry :shape-key]))
       (if lines
         (identical? lines (:lines drawn-rows))
         (= (:highlighting-key drawn-rows) (highlighting-key source)))))

(defn- with-drawn-rows
  "One line for each row. May lex, so call it while the frame has time."
  [page-object layer source]
  (if (rows-current? page-object source)
    page-object
    (let [lines (highlighted-lines layer source)
          page-geometry (get-in page-object [:visual :geometry])]
      (assoc page-object :drawn-rows {:lines lines
                                      :highlighting-key (highlighting-key source)
                                      :shape-key (:shape-key page-geometry)
                                      :rows (highlight/row-lines page-geometry lines)}))))

(defn- minimap-key [page-object source]
  [(:source-key source) (get-in page-object [:visual :geometry :shape-key])])

(defn- minimap-due?
  "Not while edited text shows, since typing would rebuild it at every key."
  [page-object source]
  (let [text-showing 0.5]
    (not (or (= (minimap-key page-object source) (:minimap-key page-object))
             (and (:lines source) (:minimap page-object) (> (:text-share page-object) text-showing))))))

(defn- with-new-minimap [page-object {:keys [minimaps]} source build]
  (minimap/release! minimaps (:minimap page-object))
  (assoc page-object :minimap (build) :minimap-key (minimap-key page-object source)))

(defn- without-minimap [page-object {:keys [minimaps]}]
  (minimap/release! minimaps (:minimap page-object))
  (assoc page-object :minimap nil :minimap-key nil))

(defn- with-minimap [page-object {:keys [minimaps] :as layer} source]
  (if (minimap-due? page-object source)
    (let [{:keys [row-count code-characters]} (get-in page-object [:visual :geometry])]
      (with-new-minimap page-object layer source
        #(minimap/of-lines minimaps (get-in page-object [:drawn-rows :rows]) row-count code-characters)))
    page-object))

(defn- host-gives-rows?
  "The page shows its files as the host read them."
  [{:keys [files]}]
  (every? #(and (:minimap-rows %) (not (:base-text %))) files))

(defn- with-host-minimap [page-object {:keys [minimaps] :as layer} source-key]
  (let [{:keys [files geometry]} (:visual page-object)
        {:keys [row-count code-characters]} geometry]
    (with-new-minimap page-object layer {:source-key source-key}
      #(minimap/of-host-rows minimaps files row-count code-characters heading-tokens))))

;; Building pages

(def ^:private unshifted
  "Of a page that stands alone. See page-shift."
  [0 0])

(defrecord ^:private Page
  ;; A record, since a frame reads and writes these for every page. What is
  ;; read most comes first, as a lookup tries the fields in order. :place is
  ;; where the page's row stands, which the camera doesn't move, and
  ;; :position where its own center does.
  [id visual on-screen? position place depth pixels-per-unit screen-x screen-y half-width-pixels half-height-pixels
   opacity see-through? clip covered appearance leaving? offset local-shift layout-position was-committed?
   text-share tiles title name minimap minimap-key drawn-rows text-ready? text-behind?
   look colors mixed accent drawn body-shown? look-geometry group body overlay holding])

(defonce ^:private unseen-material
  ;; For the meshes the pointer meets. page-bodies draws the pages.
  (three/MeshBasicMaterial.))

(defn- create-page [id visual]
  (let [^js group (three/Object3D.)
        ^js body (three/Mesh. planes/unit-plane unseen-material)
        ^js overlay (three/Object3D.)]
    (set! (.-visible body) false)
    ;; Text sits a hair in front of the glass.
    (set! (.. overlay -position -z) 0.02)
    (.add group body)
    (.add group overlay)
    (map->Page {:id id
                :group group
                :body body
                :overlay overlay
                :look (page-bodies/create-look)
                :visual visual
                :colors (palette/page-rgb (:color-spec visual))
                :appearance 0.0
                :opacity 0.0
                :leaving? false
                :offset [0 0 0]
                :local-shift unshifted
                :text-share 0.0
                :tiles {}})))

(defn- dispose-page! [page-object layer]
  (page-text/dispose-text! page-object)
  (page-text/dispose-name! page-object)
  (without-minimap page-object layer)
  (when-let [^js parent (.-parent ^js (:group page-object))]
    (.remove parent (:group page-object))))

(defn draw-again!
  "For a graphics card that lost everything, the canvases that the text is
  drawn on too."
  [{:keys [pages minimaps]}]
  (minimap/send-again! minimaps)
  (reset! pages (update-vals @pages (comp page-text/dispose-name! page-text/dispose-text!))))

(defn sync-pages!
  "Fades new pages in and missing ones out."
  [{:keys [root pages]} visuals]
  (let [updated (reduce-kv (fn [by-id id visual]
                             (let [existing (get by-id id)]
                               (cond
                                 (nil? existing)
                                 (let [created (create-page id visual)]
                                   (.add ^js root (:group created))
                                   (assoc by-id id created))

                                 (and (identical? visual (:visual existing)) (not (:leaving? existing)))
                                 by-id

                                 :else
                                 (assoc by-id id (cond-> (assoc existing :visual visual :leaving? false)
                                                   (not= (:color-spec (:visual existing)) (:color-spec visual))
                                                   (assoc :colors (palette/page-rgb (:color-spec visual))))))))
                           @pages
                           visuals)]
    (reset! pages (reduce-kv (fn [by-id id page-object]
                               (if (contains? visuals id)
                                 by-id
                                 (assoc by-id id (assoc page-object :leaving? true))))
                             updated
                             updated))))

;; Measuring pages each frame

(defn- approach-vector [current target rate elapsed]
  (if (= current target)
    current
    (mapv (fn [current-part target-part] (easing/approach current-part target-part rate elapsed)) current target)))

(defn- add-vectors [[first-x first-y first-z] [second-x second-y second-z]]
  [(+ first-x second-x) (+ first-y second-y) (+ first-z second-z)])

(defn- pill-size
  "For the names-only view."
  [{:keys [radius]} name-aspect]
  (let [name-height (max 2.2 (min 60 (* 0.2 radius)))
        text-height (* 1.4 name-height)]
    {:text-width (* name-aspect text-height)
     :text-height text-height
     :width (+ (* name-aspect text-height) (* 1.3 name-height))
     :height (* 1.75 name-height)}))

(defn shape [page-object display-mode]
  (let [geometry (get-in page-object [:visual :geometry])]
    (if (and (= :names display-mode) (:name page-object))
      (pill-size geometry (get-in page-object [:name :aspect]))
      geometry)))

(defn- glide [current destination elapsed motion]
  (let [glide-rate 6]
    (if (and current destination (pos? motion))
      (approach-vector current destination glide-rate elapsed)
      (or destination current))))

(defonce ^:private projection-scratch (three/Vector3.))

(defn- grown-shift
  "Keeps the top left corner still when an edit reshapes the page."
  [{:keys [geometry base-size]}]
  (if-let [[base-width base-height] base-size]
    [(* 0.5 (- (:width geometry) base-width)) (* -0.5 (- (:height geometry) base-height))]
    unshifted))

(defn- page-shift
  "From the layout's anchor to the page's center, for a row of paired pages
  or a reshaped page."
  [visual]
  (or (:pair-shift visual) (grown-shift visual)))

(defn- local-to-world [[local-x local-y] ^js right ^js up]
  [(+ (* local-x (.-x right)) (* local-y (.-x up)))
   (+ (* local-x (.-y right)) (* local-y (.-y up)))
   (+ (* local-x (.-z right)) (* local-y (.-z up)))])

(defn- measure-page
  "A frame's first pass: moves and fades the page, and finds where it is on
  screen. The copy it returns is the frame's own, for apply-page! to finish."
  [{:keys [^js camera ^js forward ^js right ^js up positions offset-of carried-id elapsed motion viewport
           field-of-view display-mode pinned grid-area pages-placed]}
   page-object]
  (let [{:keys [id leaving? visual]} page-object
        fade-rate 3.5
        offset-rate 4.5
        nearest-depth 0.05
        appearance (easing/approach (:appearance page-object) (if leaving? 0 1) fade-rate elapsed)
        layout-position (glide (:layout-position page-object) (get positions id) elapsed motion)
        anchor (or layout-position [0 0 0])
        wanted-offset (offset-of id anchor)
        local-shift (page-shift visual)
        previous-shift (:local-shift page-object)
        holds-corner? (or (:edited? visual) (:committed? visual) (:was-committed? page-object))
        settling-offset (if (and (not= local-shift previous-shift) (not holds-corner?))
                          (add-vectors (:offset page-object)
                                       (local-to-world (mapv - previous-shift local-shift) right up))
                          (:offset page-object))
        offset (if (= id carried-id)
                 wanted-offset
                 (approach-vector settling-offset wanted-offset offset-rate elapsed))
        pinned-place (get pinned id)
        placed-before (:place page-object)
        place-now (or (:center pinned-place) (add-vectors anchor offset))
        place (if (= place-now placed-before) placed-before place-now)
        [x y z :as position] (if (or pinned-place (identical? unshifted local-shift))
                               place
                               (add-vectors place (local-to-world local-shift right up)))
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
    (when-not (and (identical? place placed-before)
                   (= local-shift previous-shift)
                   (= appearance (:appearance page-object)))
      (vreset! pages-placed true))
    (let [^Page measured (clone page-object)]
      (set! (.-appearance measured) appearance)
      (set! (.-offset measured) offset)
      (set! (.-local-shift measured) local-shift)
      (set! (.-was-committed? measured) (:committed? visual))
      (set! (.-layout-position measured) layout-position)
      (set! (.-position measured) position)
      (set! (.-place measured) place)
      (set! (.-depth measured) depth)
      (set! (.-pixels-per-unit measured) pixels-per-unit)
      (set! (.-screen-x measured) screen-x)
      (set! (.-screen-y measured) screen-y)
      (set! (.-half-width-pixels measured) half-width-pixels)
      (set! (.-half-height-pixels measured) half-height-pixels)
      (set! (.-clip measured) (:clip pinned-place))
      (set! (.-covered measured) (when-not pinned-place grid-area))
      (set! (.-on-screen? measured) (and (> depth nearest-depth)
                                         (< (- screen-x half-width-pixels) width)
                                         (> (+ screen-x half-width-pixels) 0)
                                         (< (- screen-y half-height-pixels) height)
                                         (> (+ screen-y half-height-pixels) 0)))
      measured)))

;; Drawing pages each frame

(defn- with-text
  ":text-behind? when the frame had no time for it."
  [page-object source wants-text? {:keys [elapsed] :as frame}]
  (let [text-rate 6
        faded 0.01
        in-time? (page-text/time-left? frame)
        drawn (if (and wants-text? source in-time?)
                (let [level (page-text/tile-level (:pixels-per-unit page-object) frame)]
                  (-> page-object
                      (page-text/sync-tiles (get-in page-object [:drawn-rows :rows]) level frame)
                      (page-text/sync-title level frame)))
                page-object)
        text-share (easing/approach (:text-share drawn) (if (and wants-text? (:text-ready? drawn)) 1 0) text-rate elapsed)]
    (if (and (not wants-text?) (< text-share faded) (or (seq (:tiles drawn)) (:title drawn)))
      (page-text/dispose-text! drawn)
      (assoc drawn :text-share text-share :text-behind? (not in-time?)))))

(defn- write-geometry!
  "What follows the layout of the code."
  [look {:keys [column-width gutter-characters character-width rows columns row-count code-characters]}]
  (page-bodies/write! look page-bodies/columns column-width (* gutter-characters character-width) character-width rows)
  ;; The shader counts rows, a wrapped line taking several.
  (page-bodies/write! look page-bodies/code columns row-count code-characters 0))

(defn- write-look!
  "What can change each frame."
  [{:keys [id visual minimap text-share look] [x y z] :position} {:keys [width height]}
   {:keys [panel accent opacity pill]} {:keys [motion hovered-id still?] clock :time}]
  (let [pulse-rate 2.4
        no-minimap -1
        parse-error? (:parse-error? visual)
        pulse (if (:cyclic? visual)
                (* motion (+ 0.5 (* 0.5 (js/Math.sin (* pulse-rate clock)))))
                0)]
    (page-bodies/write! look page-bodies/place x y z opacity)
    (page-bodies/write! look page-bodies/shape width height (- 1 text-share) (:first-row minimap no-minimap))
    (page-bodies/write! look page-bodies/panel (nth panel 0) (nth panel 1) (nth panel 2) (if (= id hovered-id) 1 0))
    (page-bodies/write! look page-bodies/accent (nth accent 0) (nth accent 1) (nth accent 2) pulse)
    ;; The frame is at least a pixel and a half wide from any distance, and
    ;; three for a parse error, so a broken file shows from afar.
    (page-bodies/write! look page-bodies/border
                        (cond pill (* 0.5 (:height pill)) still? 0.4 :else 1.2)
                        (cond pill 0.12 parse-error? 0.45 still? 0.14 :else 0.32)
                        (if parse-error? 3.0 1.5)
                        (if pill 1 0))))

(defn- visibly-different?
  "By a tenth of a pixel, or a visible fade or color, the camera's own
  turning aside. Each is [place local-shift opacity text-share accent width
  height]."
  [before drawn pixels-per-unit]
  (or (nil? before)
      (let [least-pixels 0.1
            least-shade 0.002
            [place local-shift opacity text-share accent width height] drawn
            [before-place before-shift before-opacity before-text-share before-accent before-width before-height] before
            gap (fn [this that] (js/Math.abs (- this that)))
            largest-gap (fn [these those]
                          (if (identical? these those)
                            0
                            (reduce-kv (fn [largest index this] (max largest (gap this (nth those index)))) 0 these)))]
        (or (> (* pixels-per-unit (max (largest-gap place before-place)
                                       (largest-gap local-shift before-shift)
                                       (gap width before-width)
                                       (gap height before-height)))
               least-pixels)
            (> (max (gap opacity before-opacity) (gap text-share before-text-share)) least-shade)
            (> (largest-gap accent before-accent) least-shade)))))

(defn- with-mixed-colors
  "Kept until the colors or `ink` change."
  [{:keys [colors mixed] :as page-object} ink]
  (if (and mixed (= ink (:ink mixed)) (identical? colors (:colors mixed)))
    page-object
    (let [{:keys [day night]} colors]
      (assoc page-object :mixed {:ink ink
                                 :colors colors
                                 :panel (palette/mix-rgb (:panel day) (:panel night) ink)
                                 :accent (palette/mix-rgb (:accent day) (:accent night) ink)}))))

(defn- solidity
  "{:opacity :see-through?}. Always solid in the grid."
  [page-object frame]
  (if (:clip page-object)
    {:opacity 1 :see-through? false}
    (opacity/page-opacity page-object frame)))

(defn- tall-enough-for-minimap? [{:keys [visual pixels-per-unit]}]
  (let [least-pixels 14]
    (>= (* (:height (:geometry visual)) pixels-per-unit) least-pixels)))

(defn- large-enough-for-text? [{:keys [pixels-per-unit]}]
  (let [least-pixels-per-line 4.5]
    (>= pixels-per-unit least-pixels-per-line)))

(defn- settled?
  "Nothing to draw or fade, as for most pages on most frames."
  [{:keys [id on-screen? text-share title tiles] :as page-object} {:keys [display-mode source-key-of]}]
  (and (not= :names display-mode)
       (zero? text-share)
       (nil? title)
       (empty? tiles)
       (or (not on-screen?)
           (and (not (large-enough-for-text? page-object))
                (or (not (tall-enough-for-minimap? page-object))
                    (= (:minimap-key page-object) (minimap-key page-object {:source-key (source-key-of id)})))))))

(defn- built-page
  "Builds while there is time, and asks for the source text it needs."
  [page-object opacity {:keys [display-mode source-of source-key-of wanted-sources pages-changed waiting-builds] :as frame}
   layer]
  (let [{:keys [id visual pixels-per-unit on-screen?]} page-object
        names? (= :names display-mode)
        least-text-opacity 0.05
        wants-minimap? (and (not names?) on-screen? (tall-enough-for-minimap? page-object))
        wants-text? (and (not names?) on-screen? (large-enough-for-text? page-object) (> opacity least-text-opacity))
        source-key (when wants-minimap? (source-key-of id))
        minimap-stale? (and wants-minimap? (not= (:minimap-key page-object) (minimap-key page-object {:source-key source-key})))
        from-host? (and minimap-stale? (host-gives-rows? visual))
        host-minimap-waits? (and from-host? (not (page-text/time-left? frame)))
        page-object (if (and from-host? (not host-minimap-waits?))
                      (page-text/building frame #(with-host-minimap page-object layer source-key))
                      page-object)
        needs-source? (or wants-text? (and minimap-stale? (not from-host?)))
        source (when needs-source? (source-of id))
        minimap-waits? (fn [drawn-page] (and source wants-minimap? (minimap-due? drawn-page source)))
        builds? (and source (or wants-text? (minimap-waits? page-object)) (page-text/time-left? frame))
        shown (-> (if builds?
                    (page-text/building frame #(cond-> (with-drawn-rows page-object layer source)
                                                 wants-minimap? (with-minimap layer source)))
                    page-object)
                  (with-text source wants-text? frame)
                  (cond-> names? (page-text/sync-name frame)))
        text-due? (and source wants-text? (or (:text-behind? shown) (not (:text-ready? shown))))]
    (when (and needs-source? (nil? source))
      (vswap! wanted-sources conj [id (* (:height (:geometry visual)) pixels-per-unit)]))
    ;; A page drawing its text keeps frames coming. Waiting minimaps don't,
    ;; since a large cloud has many when it opens.
    (when (or text-due? host-minimap-waits? (minimap-waits? shown))
      (vswap! waiting-builds inc))
    (when text-due?
      (vreset! pages-changed true))
    shown))

(defn- apply-page!
  "A frame's second pass: how solid the page is, what it shows, and how it looks."
  [page-object {:keys [ink display-mode pages-changed] :as frame} layer]
  (let [{:keys [opacity see-through?]} (solidity page-object frame)
        colored (with-mixed-colors page-object ink)
        {:keys [visual mixed text-share on-screen? pixels-per-unit place local-shift look-geometry look] :as shown}
        (if (settled? page-object frame)
          colored
          (built-page colored opacity frame layer))
        least-visible 0.003
        geometry (:geometry visual)
        large-name (:name shown)
        pill (when (and large-name (= :names display-mode)) (pill-size geometry (:aspect large-name)))
        {:keys [width height] :as size} (or pill geometry)
        accent (:accent mixed)
        drawn [place local-shift opacity text-share accent width height]]
    ;; Moving or fading keeps frames coming.
    (when (visibly-different? (:drawn page-object) drawn pixels-per-unit)
      (vreset! pages-changed true))
    ;; A page off screen gets its size and look once it shows, which saves a
    ;; large cloud most of this work.
    (when on-screen?
      (.set (.-scale ^js (:body shown)) width height 1)
      (when-not (identical? geometry look-geometry)
        (write-geometry! look geometry))
      (write-look! shown size {:panel (:panel mixed) :accent accent :opacity opacity :pill pill} frame)
      (when (or large-name (:title shown) (seq (:tiles shown)))
        (page-text/set-text-opacity! shown opacity pill)))
    (let [^Page finished shown]
      (set! (.-opacity finished) opacity)
      (set! (.-accent finished) accent)
      (set! (.-see-through? finished) see-through?)
      (set! (.-drawn finished) drawn)
      (set! (.-body-shown? finished) (and on-screen? (> opacity least-visible)))
      (set! (.-look-geometry finished) (if on-screen? geometry look-geometry))
      finished)))

(def ^:private minimap-rgb
  (let [last-asked (atom nil)]
    (fn [code-colors]
      (let [[asked table] @last-asked]
        (if (identical? asked code-colors)
          table
          (let [rgb-of (fn [sky token-kind] (color/hex->rgb (:color (code-colors/style code-colors sky token-kind))))
                computed (into {}
                               (map (fn [token-kind]
                                      [token-kind {:day (rgb-of :day token-kind) :night (rgb-of :night token-kind)}]))
                               runs/kinds)]
            (reset! last-asked [code-colors computed])
            computed))))))

(def ^:private mark-rgb
  "In the order line-marks/kinds numbers them."
  (mapv (fn [kind]
          (let [color-key (get line-marks/color-keys kind)]
            {:day (color/oklch->rgb (palette/color-of :day color-key))
             :night (color/oklch->rgb (palette/color-of :night color-key))}))
        line-marks/kinds))

(defn- update-shared-colors! [{:keys [syntax-colors ink-color mark-colors mark-strengths]} code-colors ink]
  (let [kind-rgb (minimap-rgb code-colors)
        blended (fn [token-kind]
                  (let [{:keys [day] night-rgb :night} (get kind-rgb token-kind)]
                    (palette/mix-rgb day night-rgb ink)))]
    (doseq [[kind-index token-kind] (map-indexed vector runs/kinds)]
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

(defn- with-room-made
  "Pages off screen give up their minimaps for those on screen without one."
  [measured {:keys [minimaps] :as layer}]
  (let [room-given-up? (fn [{:keys [on-screen? minimap]}] (and (not on-screen?) (:first-row minimap)))
        without-room? (fn [{:keys [minimap]}] (and minimap (nil? (:first-row minimap))))]
    (if (some room-given-up? (vals measured))
      (do (minimap/made-room! minimaps)
          (update-vals measured (fn [page-object]
                                  (cond-> page-object
                                    (or (room-given-up? page-object) (without-room? page-object))
                                    (without-minimap layer)))))
      measured)))

(defn- largest-first
  "Pages on screen, then the rest."
  [measured]
  (let [on-screen #js []
        off-screen #js []]
    (reduce-kv (fn [_ _id {:keys [on-screen? half-height-pixels] :as page-object}]
                 (if on-screen?
                   (.push on-screen #js {:page page-object :size half-height-pixels})
                   (.push off-screen page-object))
                 nil)
               nil
               measured)
    (.sort on-screen (fn [^js first-page ^js second-page] (- (.-size second-page) (.-size first-page))))
    (.concat (.map on-screen (fn [^js sized-page] (.-page sized-page))) off-screen)))

(defn update-pages!
  "Returns the ids that want source text, largest first. :build-budget is
  in milliseconds. With :still?, as on the board, text is drawn at exactly
  its size on screen, and edges are finer."
  [{:keys [pages shared minimaps progress] :as layer} frame]
  (let [wanted-sources (volatile! [])
        pages-changed (volatile! false)
        pages-placed (volatile! false)
        frame (assoc frame :pages-placed pages-placed)
        waiting-builds (volatile! 0)
        most-waiting-builds 48
        gone 0.01
        least-holding 0.001
        measured (-> (reduce-kv (fn [by-id id page-object]
                                  (if (and (:leaving? page-object) (< (:appearance page-object) gone))
                                    (do (dispose-page! page-object layer)
                                        (vreset! pages-changed true)
                                        (vreset! pages-placed true)
                                        by-id)
                                    (assoc! by-id id (measure-page frame page-object))))
                                (transient {})
                                @pages)
                     persistent!
                     (cond-> (minimap/full? minimaps) (with-room-made layer)))
        examined (when-let [page-object (get measured (:examined-id frame))]
                   (let [holding (opacity/holding-pivot page-object frame)]
                     (when (> holding least-holding)
                       (assoc page-object :holding holding))))
        frame (assoc frame
                     :build-spent (volatile! 0)
                     :wanted-sources wanted-sources
                     :pages-changed pages-changed
                     :waiting-builds waiting-builds
                     :examined examined)]
    (update-shared-colors! shared (:code-colors frame) (:ink frame))
    (reset! pages (persistent!
                   (reduce (fn [by-id page-object]
                             (assoc! by-id (:id page-object) (apply-page! page-object frame layer)))
                           (transient measured)
                           (largest-first measured))))
    (swap! progress #(cond-> (assoc % :changed? @pages-changed :building? (pos? @waiting-builds))
                       @pages-changed (update :version inc)
                       @pages-placed (update :placing inc)))
    (if (> @waiting-builds most-waiting-builds)
      []
      (into [] (comp (map first) (distinct)) (sort-by (comp - second) @wanted-sources)))))

(defn draw-bodies!
  "Once everything over the pages is placed and has its layer.
  `between-depths` are where other things stand."
  [{:keys [pages bodies]} between-depths]
  (let [own-parts 2 ; the body the pointer meets, and the overlay
        shown #js []]
    (reduce-kv (fn [_ _id {:keys [^js group ^js body ^js overlay look depth body-shown?]}]
                 (when body-shown?
                   (.push shown #js {:look look :group group :layers (.. body -layers -mask) :depth depth :order (.-id body)
                                     :endsRun (or (pos? (.. overlay -children -length))
                                                  (> (.. group -children -length) own-parts))}))
                 nil)
               nil
               @pages)
    (page-bodies/draw! bodies shown between-depths)))

(defn changed?
  "The last frame moved, faded, or removed a page, or drew its text."
  [layer]
  (:changed? @(:progress layer)))

(defn building?
  "A page is waiting for its text or minimap."
  [layer]
  (:building? @(:progress layer)))

(defn version
  "Grows with every change to any page."
  [layer]
  (:version @(:progress layer)))

(defn placing
  "Grows when a page moves or fades, not when the camera turns."
  [layer]
  (:placing @(:progress layer)))

;; Questions about pages

(defn within-cell
  "Keeps a screen point inside the page's grid cell, with room on both sides."
  [{:keys [clip]} [x y] left-room right-room]
  (if clip
    [(min (max x (+ (:left clip) left-room)) (- (+ (:left clip) (:width clip)) right-room)) y]
    [x y]))

(defn hidden-at?
  "Outside its cell for a page in the grid, or under the grid for one in the cloud."
  [{:keys [clip covered]} [x y]]
  (let [inside? (fn [{:keys [left top width height]}]
                  (and (<= left x (+ left width)) (<= top y (+ top height))))]
    (boolean (if clip
               (not (inside? clip))
               (and covered (inside? covered))))))

(defn page-of [{:keys [pages]} id]
  (get @pages id))

(defn page-with-lines
  "The page with id, placing the lines a change would leave when it is
  `proposed?`, as on a tour's slide."
  [layer id proposed?]
  (when-let [page-object (page-of layer id)]
    (cond-> page-object proposed? (update :visual :proposed))))

(defn all-pages [{:keys [pages]}]
  (vals @pages))

(defn pages-with
  "Those that show the file."
  [layer path]
  (filter (fn [{:keys [visual leaving?]}] (and (not leaving?) (some #(= path (:path %)) (:files visual))))
          (all-pages layer)))

(defn body-meshes
  "[[mesh page]], for pages solid enough to point at."
  [{:keys [pages]}]
  (let [least-pointable 0.08]
    (for [page-object (vals @pages)
          :when (and (not (:leaving? page-object))
                     (not (:see-through? page-object))
                     (> (:opacity page-object 0) least-pointable))]
      [(:body page-object) page-object])))

(defn local-point [page-object ^js texture-point display-mode]
  (let [{:keys [width height]} (shape page-object display-mode)]
    [(* width (- (.-x texture-point) 0.5)) (* height (- (.-y texture-point) 0.5))]))

(defn local-at-pixels
  "Page-local, of a point on screen."
  [{:keys [screen-x screen-y pixels-per-unit]} {:keys [x y]}]
  [(/ (- x screen-x) pixels-per-unit) (/ (- screen-y y) pixels-per-unit)])

(defn line-at-point
  "{:panel-line :origin}, or nil, as on a page showing its committed text."
  [page-object local]
  (let [{:keys [geometry files committed?]} (:visual page-object)]
    (when-let [panel-line (when-not committed? (page/line-at geometry local))]
      (when-let [origin (page/panel-line-origin files panel-line)]
        {:panel-line panel-line :origin (dissoc origin :heading? :other-version?)}))))

(defn line-beside
  "The line now by a point on a page side by side, nil on any other."
  [{:keys [visual]} local]
  (when (:line-rows visual)
    (page/line-beside visual local)))

(defn line-local-point
  "The first line when the page lacks this one."
  [page-object path line]
  (page/line-point (:visual page-object) path line))
