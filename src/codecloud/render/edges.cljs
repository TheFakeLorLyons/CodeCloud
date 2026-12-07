(ns codecloud.render.edges
  "Dependency edges as ribbons of constant screen width on shallow arcs,
  bent by the vertex shader and fading from source to target color. Cycles
  are red, import loops amber, and edges into headers or interfaces dashed."
  (:require ["three" :as three]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.scene :as scene]
            [codecloud.render.planes :as planes]
            [codecloud.render.shaders :as shaders]))

(def ^:private segments-per-edge
  "Straight pieces that make up one arc."
  20)

(def ^:private vertices-per-edge (* 2 (inc segments-per-edge)))

(def ^:private per-edge-attributes
  "Attributes that hold one value per edge, by name and size."
  {"edgeStart" 3
   "edgeEnd" 3
   "endRadii" 2
   "startColor" 4
   "endColor" 3
   "edgeWidth" 1
   "flow" 1
   "dashed" 1})

(defn- edge-material []
  (three/ShaderMaterial.
   #js {:vertexShader shaders/edge-vertex
        :fragmentShader shaders/edge-fragment
        :transparent true
        :depthWrite false
        :side three/DoubleSide
        :uniforms #js {:viewport #js {:value (three/Vector2. 1 1)}
                       :cameraRight #js {:value (three/Vector3. 1 0 0)}
                       :cameraUp #js {:value (three/Vector3. 0 1 0)}
                       :time #js {:value 0.0}
                       :motion #js {:value 1.0}}}))

(defn create-layer [^js scene]
  {:scene scene
   :material (edge-material)
   :mesh (atom nil)
   :edges (atom [])
   :topology (atom nil)
   :written (atom nil)})

(defn- build-geometry
  "One ribbon of `segments-per-edge` segments, drawn once for each edge,
  with each edge's ends and look given per edge."
  [edge-count]
  (let [progress (js/Float32Array. vertices-per-edge)
        sides (js/Float32Array. vertices-per-edge)
        bends (js/Float32Array. vertices-per-edge)
        indices (js/Uint16Array. (* 6 segments-per-edge))
        ^js geometry (three/InstancedBufferGeometry.)
        bend-amount 0.12]
    (dotimes [point-index (inc segments-per-edge)]
      (doseq [[side-index side] [[0 -1] [1 1]]]
        (let [vertex (+ (* 2 point-index) side-index)]
          (aset progress vertex (/ point-index segments-per-edge))
          (aset sides vertex side)
          (aset bends vertex bend-amount))))
    (dotimes [segment segments-per-edge]
      (doseq [[slot offset] (map-indexed vector [0 1 2 1 3 2])]
        (aset indices (+ (* 6 segment) slot) (+ (* 2 segment) offset))))
    (.setAttribute geometry "position" (three/BufferAttribute. (js/Float32Array. (* 3 vertices-per-edge)) 3))
    (.setAttribute geometry "progress" (three/BufferAttribute. progress 1))
    (.setAttribute geometry "side" (three/BufferAttribute. sides 1))
    (.setAttribute geometry "bend" (three/BufferAttribute. bends 1))
    (.setIndex geometry (three/BufferAttribute. indices 1))
    (doseq [[attribute-name item-size] per-edge-attributes]
      (.setAttribute geometry attribute-name (planes/dynamic-attribute three/InstancedBufferAttribute item-size edge-count)))
    (set! (.-instanceCount geometry) edge-count)
    geometry))

(defn sync-edges!
  "Takes the edges to draw. The mesh is rebuilt only when the set of edges
  changes; looks are refreshed every frame."
  [{:keys [scene material mesh edges topology]} edge-visuals]
  (let [next-topology (mapv (juxt :from :to) edge-visuals)]
    (reset! edges edge-visuals)
    (when (not= next-topology @topology)
      (reset! topology next-topology)
      (when-let [^js previous @mesh]
        (.remove ^js scene previous)
        (.dispose (.-geometry previous)))
      (if (seq edge-visuals)
        (let [^js edge-mesh (three/Mesh. (build-geometry (count edge-visuals)) material)]
          (set! (.-frustumCulled edge-mesh) false)
          (set! (.-renderOrder edge-mesh) 0)
          (.add ^js scene edge-mesh)
          (reset! mesh edge-mesh))
        (reset! mesh nil)))))

(defn- edge-look [{:keys [cyclic? cycle-warning? heavy? role kind emphasis]}]
  (let [quiet? (contains? scene/quiet-edge-kinds kind)]
    {:alpha (* emphasis (cond cyclic? 1.0 cycle-warning? 0.9 role 0.95 heavy? 0.85 quiet? 0.4 :else 0.6))
     :width (cond cyclic? 4.0 heavy? 3.6 cycle-warning? 3.2 role 3.0 quiet? 1.6 :else 2.2)
     :flow (cond cyclic? 1.0 cycle-warning? 0.8 role 0.7 heavy? 0.5 :else 0.15)}))

(defn- write! [^js vertex-array index values]
  (let [base (* index (count values))]
    (dotimes [offset (count values)]
      (aset vertex-array (+ base offset) (nth values offset)))))

(defn- write-edges!
  "Writes every edge's ends, radii, colors, width, flow, and dashing into
  the geometry for the shader."
  [^js geometry edge-list ends-of pixel-ratio {cycle-color :cycle warning-color :warning plain-color :plain
                                               missing-end :missing}]
  (let [array-of (fn [attribute-name] (.-array (.getAttribute geometry attribute-name)))
        start-array (array-of "edgeStart")
        end-array (array-of "edgeEnd")
        radii-array (array-of "endRadii")
        start-color-array (array-of "startColor")
        end-color-array (array-of "endColor")
        width-array (array-of "edgeWidth")
        flow-array (array-of "flow")
        dashed-array (array-of "dashed")]
    (doseq [[edge-index {:keys [from to cyclic? cycle-warning? into-declaration?] :as edge}] (map-indexed vector edge-list)]
      (let [from-end (ends-of from)
            to-end (ends-of to)
            {:keys [alpha width flow]} (edge-look edge)
            {start-position :position start-radius :radius start-presence :presence start-color :color} (or from-end missing-end)
            {end-position :position end-radius :radius end-presence :presence end-color :color} (or to-end missing-end)
            presence (if (and from-end to-end) (min start-presence end-presence) 0)
            loop-color (cond cyclic? cycle-color cycle-warning? warning-color :else nil)
            [start-red start-green start-blue] (or loop-color start-color plain-color)]
        (write! start-array edge-index start-position)
        (write! end-array edge-index end-position)
        (write! radii-array edge-index [start-radius end-radius])
        (write! start-color-array edge-index [start-red start-green start-blue (* alpha presence)])
        (write! end-color-array edge-index (or loop-color end-color plain-color))
        (aset width-array edge-index (* width pixel-ratio))
        (aset flow-array edge-index flow)
        (aset dashed-array edge-index (if into-declaration? 1.0 0.0))))
    (doseq [attribute-name (keys per-edge-attributes)]
      (set! (.-needsUpdate (.getAttribute geometry attribute-name)) true))))

(defn update-edges!
  "Refreshes the edges each frame. `ends-of` gives an id's {:position
  :radius :presence :color} or nil, and edges fade with their fainter end.
  They are written again only when they, the pages, or the sky change."
  [{:keys [material mesh edges written]} {:keys [ends-of ink ^js camera viewport-width viewport-height pixel-ratio
                                                 motion pages-version] clock :time}]
  (when-let [^js edge-mesh @mesh]
    (let [^js uniforms (.-uniforms ^js material)
          ^js world (.-matrixWorld camera)
          written-key [@edges edge-mesh pages-version ink pixel-ratio]]
      (when (not= written-key @written)
        (reset! written written-key)
        (let [plain-color (palette/blended-rgb :edge ink)]
          (write-edges! (.-geometry edge-mesh) @edges ends-of pixel-ratio
                        {:cycle (palette/blended-rgb :cycle ink)
                         :warning (palette/blended-rgb :cycle-warning ink)
                         :plain plain-color
                         :missing {:position [0 0 0] :radius 0 :presence 0 :color plain-color}})))
      (.set (.-value (.-viewport uniforms)) (* viewport-width pixel-ratio) (* viewport-height pixel-ratio))
      (.setFromMatrixColumn (.-value (.-cameraRight uniforms)) world 0)
      (.setFromMatrixColumn (.-value (.-cameraUp uniforms)) world 1)
      (set! (.-value (.-time uniforms)) clock)
      (set! (.-value (.-motion uniforms)) motion))))
