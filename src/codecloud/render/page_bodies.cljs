(ns codecloud.render.page-bodies
  "The glass of all pages, drawn far to near in few calls. Pages with
  nothing drawn between them share one instanced mesh."
  (:require ["three" :as three]
            [codecloud.presentation.page :as page]
            [codecloud.render.minimap :as minimap]
            [codecloud.render.planes :as planes]
            [codecloud.render.shaders :as shaders]))

;; A page's look is seven vectors of four numbers, as the shader reads them.

(def place
  "x, y, z, and opacity." 0)
(def shape
  "Width, height, the minimap's opacity, and its first texture row or -1." 1)
(def panel
  "The glass's color, and the light of a hover." 2)
(def accent
  "The edge's color, and a cycle's pulse." 3)
(def columns
  "A column's width, its gutter's, a character's, and rows to a column." 4)
(def code
  "Columns, rows, and characters to a row." 5)
(def border
  "The corner's radius, the edge's width in world units and in pixels, and
  1 for a name alone." 6)

(def ^:private attribute-names
  {place "pagePlace" shape "pageShape" panel "pagePanel" accent "pageAccent"
   columns "pageColumns" code "pageCode" border "pageBorder"})

(def ^:private vector-size 4)

(def ^:private look-size (* vector-size (count attribute-names)))

(defn create-look []
  (js/Float32Array. look-size))

(defn write!
  "`vector-index` is `place` or another of those above."
  [^js look vector-index first-number second-number third-number fourth-number]
  (let [start (* vector-size vector-index)]
    (aset look start first-number)
    (aset look (+ start 1) second-number)
    (aset look (+ start 2) third-number)
    (aset look (+ start 3) fourth-number)))

(defn- body-material [{:keys [syntax-colors ink-color mark-colors mark-strengths minimaps]}]
  (three/ShaderMaterial.
   #js {:vertexShader shaders/page-vertex
        :fragmentShader shaders/page-fragment
        :transparent true
        :depthWrite false
        :depthTest false
        :defines #js {:SLOTS_PER_LINE minimap/slots-per-line
                      :LINES_PER_TEXTURE_ROW minimap/lines-per-texture-row}
        :uniforms #js {:headerHeight #js {:value page/header-height}
                       :padding #js {:value page/padding}
                       :columnGap #js {:value page/column-gap}
                       :inkColor ink-color
                       :markColors mark-colors
                       :markStrengths mark-strengths
                       :syntaxColors syntax-colors
                       :minimap (:uniform minimaps)}}))

(defn create-layer [root shared]
  {:root root
   :material (body-material shared)
   :meshes (atom [])})

;; Runs

(defn- run-geometry
  "Copies the unit square, since disposing of a geometry frees its attributes."
  [capacity]
  (let [^js geometry (three/InstancedBufferGeometry.)
        ^js looks (three/InstancedInterleavedBuffer. (js/Float32Array. (* look-size capacity)) look-size)]
    (.setUsage looks three/DynamicDrawUsage)
    (.setIndex geometry (.clone (.-index planes/unit-plane)))
    (.setAttribute geometry "position" (.clone (.getAttribute planes/unit-plane "position")))
    (.setAttribute geometry "uv" (.clone (.getAttribute planes/unit-plane "uv")))
    (doseq [[vector-index attribute-name] attribute-names]
      (.setAttribute geometry attribute-name
                     (three/InterleavedBufferAttribute. looks vector-size (* vector-size vector-index))))
    {:geometry geometry :looks looks :capacity capacity}))

(defn- run-mesh [{:keys [^js root material]}]
  (let [{:keys [geometry] :as sized} (run-geometry 1)
        ^js mesh (three/Mesh. geometry material)]
    (set! (.-renderOrder mesh) 2)
    (set! (.-frustumCulled mesh) false)
    (.add root mesh)
    (assoc sized :mesh mesh)))

(defn- sized-for! [{:keys [meshes] :as layer} index page-count]
  (when (= index (count @meshes))
    (swap! meshes conj (run-mesh layer)))
  (let [{:keys [capacity ^js mesh ^js geometry] :as run} (nth @meshes index)]
    (if (<= page-count capacity)
      run
      (let [larger (assoc (run-geometry (* 2 page-count)) :mesh mesh)]
        (.dispose geometry)
        (set! (.-geometry mesh) (:geometry larger))
        (swap! meshes assoc index larger)
        larger))))

(defn- draw-run!
  "Sorted into the scene where its nearest page stands."
  [layer index ^js bodies start end]
  (let [page-count (- end start)
        {:keys [^js mesh ^js geometry ^js looks]} (sized-for! layer index page-count)
        ^js nearest (aget bodies (dec end))]
    (dotimes [place page-count]
      (.set (.-array looks) (.-look ^js (aget bodies (+ start place))) (* look-size place)))
    (.clearUpdateRanges looks)
    (.addUpdateRange looks 0 (* look-size page-count))
    (set! (.-needsUpdate looks) true)
    (set! (.-instanceCount geometry) page-count)
    (.copy (.-position mesh) (.. nearest -group -position))
    (set! (.. mesh -layers -mask) (.-layers nearest))
    (set! (.-visible mesh) true)))

(defn draw!
  "`bodies` are #js {:look :group :layers :depth :order :endsRun}. No run
  crosses `between-depths`, where something else stands."
  [{:keys [meshes] :as layer} ^js bodies between-depths]
  (.sort bodies (fn [^js first-body ^js second-body]
                  (let [nearer (- (.-depth second-body) (.-depth first-body))]
                    (if (zero? nearer) (- (.-order first-body) (.-order second-body)) nearer))))
  (let [body-count (.-length bodies)
        parted? (fn [^js far-body ^js near-body]
                  (or (.-endsRun far-body)
                      (not= (.-layers far-body) (.-layers near-body))
                      (some #(>= (.-depth far-body) % (.-depth near-body)) between-depths)))
        run-count (loop [run-index 0
                         start 0
                         end 1]
                    (cond
                      (>= start body-count) run-index
                      (and (< end body-count) (not (parted? (aget bodies (dec end)) (aget bodies end))))
                      (recur run-index start (inc end))
                      :else (do (draw-run! layer run-index bodies start end)
                                (recur (inc run-index) end (inc end)))))]
    (doseq [{:keys [^js mesh]} (drop run-count @meshes)]
      (set! (.-visible mesh) false))))
