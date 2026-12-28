(ns codecloud.render.camera
  "Camera geometry: directions, distances for an apparent size, and points
  on screen."
  (:require ["three" :as three]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.navigation :as navigation]))

(defn shifted [[x y z] ^js direction distance]
  [(+ x (* distance (.-x direction))) (+ y (* distance (.-y direction))) (+ z (* distance (.-z direction)))])

(defn viewport
  "In CSS pixels, of the screen or of a slide's view."
  [{:keys [viewport frame]}]
  (or viewport (:viewport @frame {:width 1280 :height 800})))

(defn viewport-height [app]
  (:height (viewport app)))

(defn- editor-line-pixels
  "VS Code reads 0 as automatic, and values below 8 as multiples of the font size."
  [{:keys [size line-height]}]
  (let [font-size (or size 14)
        automatic-ratio 1.35
        multiple-limit 8]
    (cond
      (or (nil? line-height) (zero? line-height)) (* automatic-ratio font-size)
      (< line-height multiple-limit) (* line-height font-size)
      :else line-height)))

(defn editor-font [state]
  (let [font (:editor-font state)]
    {:family (:family font)
     :size (or (:size font) 14)
     :line-pixels (editor-line-pixels font)}))

(defn reading-pixels
  "Pixels per line when code shows at the editor's size."
  [app]
  (editor-line-pixels (:editor-font @(:state app))))

(defn basis
  "Right, up, and forward."
  [app]
  (let [^js camera (:camera app)
        ^js world (.-matrixWorld camera)]
    {:right (.setFromMatrixColumn (three/Vector3.) world 0)
     :up (.setFromMatrixColumn (three/Vector3.) world 1)
     :forward (.getWorldDirection camera (three/Vector3.))}))

(defn vector-of [^js three-vector]
  [(.-x three-vector) (.-y three-vector) (.-z three-vector)])

(defn depth-along [^js camera ^js forward [x y z]]
  (let [^js camera-position (.-position camera)]
    (+ (* (- x (.-x camera-position)) (.-x forward))
       (* (- y (.-y camera-position)) (.-y forward))
       (* (- z (.-z camera-position)) (.-z forward)))))

(defn screen-point
  "In CSS pixels."
  [app [x y z]]
  (let [^js projected (.project (three/Vector3. x y z) (:camera app))
        {:keys [width height]} (viewport app)]
    [(* (+ 1 (.-x projected)) 0.5 width) (* (- 1 (.-y projected)) 0.5 height)]))

(defn point-ahead [app distance]
  (let [^js camera (:camera app)
        {:keys [^js forward]} (basis app)]
    (vector-of (.addScaledVector (.clone (.-position camera)) forward distance))))

(defn distance-for-pixels-per-unit [app pixels-per-unit]
  (zoom/distance-for-scale pixels-per-unit navigation/field-of-view (viewport-height app)))

(defn point-at-pixels
  "World point under a screen point, as far away as code shows at `pixels`
  per line."
  [app [screen-x screen-y] pixels]
  (let [{:keys [width height]} (viewport app)
        {:keys [^js right ^js up ^js forward]} (basis app)
        ^js eye (.-position ^js (:camera app))
        depth (distance-for-pixels-per-unit app pixels)
        world-per-pixel (/ 1 pixels)
        across (* world-per-pixel (- screen-x (* 0.5 width)))
        rise (* world-per-pixel (- (* 0.5 height) screen-y))]
    [(+ (.-x eye) (* depth (.-x forward)) (* across (.-x right)) (* rise (.-x up)))
     (+ (.-y eye) (* depth (.-y forward)) (* across (.-y right)) (* rise (.-y up)))
     (+ (.-z eye) (* depth (.-z forward)) (* across (.-z right)) (* rise (.-z up)))]))

(defn open-span
  "[left right] of the view beside the dock, all of it while the dock's
  panes are minimized."
  [app]
  (let [{:keys [width]} (viewport app)
        middle (* 0.5 width)
        panel-gap 16
        ^js dock (when-not (:viewport app) (.querySelector js/document ".hud-dock.has-expanded"))]
    (if dock
      (let [^js box (.getBoundingClientRect dock)]
        (if (.closest dock ".is-flipped")
          [(min middle (+ (.-right box) panel-gap)) width]
          [0 (max middle (- width (- (.-innerWidth js/window) (.-left box)) panel-gap))]))
      [0 width])))

(defn open-width [app]
  (let [[left right] (open-span app)]
    (- right left)))

(defn- open-band
  "[top bottom] between the title and the timeline, or the REPL pane when
  it covers the lower half."
  [app]
  (let [{:keys [height]} (viewport app)
        title-pixels 64
        timeline-pixels 84
        bottom (- height timeline-pixels)
        ^js repl (.querySelector js/document ".hud-repl.is-open")
        repl-top (when repl (.-top (.getBoundingClientRect repl)))
        ;; A pane that leaves less than this above it is drawn around, not
        ;; above.
        least-band 260]
    [title-pixels (if (and repl-top (> repl-top (* 0.5 height)) (>= (- repl-top title-pixels) least-band))
                    (min bottom repl-top)
                    bottom)]))

(def ^:private fill-share
  "How much of the open view a fitted area fills."
  0.84)

(defn fitting-pixels-per-unit
  "For an area centered on the whole view."
  [app width height]
  (let [{viewport-width :width view-height :height} (viewport app)
        uncovered-width (open-width app)
        half-open-width (if (< uncovered-width viewport-width)
                          (max (* 0.25 viewport-width) (- uncovered-width (* 0.5 viewport-width)))
                          (* 0.5 viewport-width))]
    (min (/ (* fill-share view-height) height)
         (/ (* fill-share 2 half-open-width) width))))

(defn open-fitting-pixels-per-unit
  "For an area `panel-shift` centers beside the side pane."
  [app width height]
  (min (/ (* fill-share (viewport-height app)) height)
       (/ (* fill-share (open-width app)) width)))

(defn- world-per-pixel [app distance]
  (let [{:keys [height]} (viewport app)
        half-angle-tangent (js/Math.tan (/ (* navigation/field-of-view js/Math.PI) 360))]
    (/ (* 2 distance half-angle-tangent) height)))

(defn panel-shift
  "World distance right, or left when negative, to center the view beside
  the side pane."
  [app distance]
  (let [{:keys [width]} (viewport app)
        [left right] (open-span app)]
    (* 0.5 (- width left right) (world-per-pixel app distance))))

(defn band-shift
  "World distance down, to center the view between the bars."
  [app distance]
  (let [{:keys [height]} (viewport app)
        [top bottom] (open-band app)]
    (* (- (* 0.5 height) (* 0.5 (+ top bottom))) (world-per-pixel app distance))))

(defn fitting-distance
  "`extents` are {:position :width :height}."
  [app [center-x center-y center-z] extents]
  (let [{:keys [^js right ^js up ^js forward]} (basis app)
        {:keys [height]} (viewport app)
        title-and-timeline-pixels (if (:viewport app) 0 190)
        open-share (/ (max (min 200 height) (- height title-and-timeline-pixels)) height)
        half-angle-tangent (js/Math.tan (/ (* navigation/field-of-view js/Math.PI) 360))
        tangent-vertical (* open-share half-angle-tangent)
        tangent-horizontal (* half-angle-tangent (/ (open-width app) height))
        margin 1.04
        ^js offset (three/Vector3.)]
    (* margin
       (reduce max 1
               (for [{[x y z] :position extent-width :width extent-height :height} extents
                     :let [_ (.set offset (- x center-x) (- y center-y) (- z center-z))
                           toward-camera (- (.dot offset forward))]]
                 (max (+ toward-camera (/ (+ (js/Math.abs (.dot offset right)) (* 0.5 extent-width)) tangent-horizontal))
                      (+ toward-camera (/ (+ (js/Math.abs (.dot offset up)) (* 0.5 extent-height)) tangent-vertical))))))))

(defn pointer-ray
  "From normalized device coordinates."
  [app ndc-x ndc-y]
  (let [^js raycaster (three/Raycaster.)]
    (.setFromCamera raycaster (three/Vector2. ndc-x ndc-y) (:camera app))
    raycaster))

(defn fly-to!
  "Brings `position` to the middle of what the side panes leave open."
  [app position distance duration]
  (let [{:keys [right]} (basis app)]
    (navigation/fly-to! (:controller app) (shifted position right (panel-shift app distance)) distance duration)))
