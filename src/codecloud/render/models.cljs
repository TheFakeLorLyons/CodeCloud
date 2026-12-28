(ns codecloud.render.models
  "Models among the pages. They are drawn after the sky and before the
  cloud, into the same depth, so a tower hides what is behind it and a page
  before it covers it."
  (:require ["three" :as three]
            ["three/examples/jsm/loaders/GLTFLoader.js" :refer [GLTFLoader]]
            [clojure.string :as string]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.easing :as easing]
            [codecloud.presentation.models :as models]
            [codecloud.presentation.opacity :as opacity]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.sky-state :as sky-state]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.camera :as camera]
            [codecloud.render.driver-faults :as driver-faults]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]
            [codecloud.render.planes :as planes]
            [codecloud.render.shaders :as shaders]
            [goog.object :as object]))

(defn create-layer
  "Holds nothing for the graphics until the first model comes."
  []
  {:state (atom {:models {} :stage nil})
   :marks (atom [])})

;; Light

(def ^:private lights
  "Colors and strengths of the sun or moon, and of the light from the sky
  above and the ground below. Then the sky that surfaces mirror, and how
  strongly."
  (let [mirrored (fn [hour below strength]
                   {:above (palette/hex-of hour :sky-zenith) :horizon (palette/hex-of hour :sky-horizon) :below below :mirrored strength})]
    {:day (merge {:sun "#fff0d8" :sun-strength 2.8 :sky "#c3dcf5" :ground "#8f9aa6" :sky-strength 0.9}
                 (mirrored :day "#31414f" 0.75))
     :dusk (merge {:sun "#ffb684" :sun-strength 2.4 :sky "#b3a6cf" :ground "#5d5468" :sky-strength 1.0}
                  (mirrored :dusk "#2b2436" 0.75))
     :night (merge {:sun "#b4c8f5" :sun-strength 0.8 :sky "#4a5a86" :ground "#171b2c" :sky-strength 1.3}
                   (mirrored :night "#05070f" 1.0))}))

(defn- light-at [night]
  (let [dusk (sky-state/dusk-amount night)]
    (merge-with (fn [day-value [dusk-value night-value]]
                  (if (number? day-value)
                    (+ (* (- 1 dusk) (+ day-value (* night (- night-value day-value)))) (* dusk dusk-value))
                    (-> (three/Color. day-value)
                        (.lerp (three/Color. night-value) night)
                        (.lerp (three/Color. dusk-value) dusk))))
                (:day lights)
                (merge-with vector (:dusk lights) (:night lights)))))

(def ^:private sky-radius 10)

(defn- new-mirror
  "What the mirrored sky is painted from: the inside of a sphere, whose
  colors `mirror-sky!` sets."
  [^js renderer]
  (let [^js sphere (three/SphereGeometry. sky-radius 32 24)
        vertex-count (.-count ^js (.getAttribute sphere "position"))
        ^js scene (three/Scene.)]
    (.setAttribute sphere "color" (three/BufferAttribute. (js/Float32Array. (* 3 vertex-count)) 3))
    (.add scene (three/Mesh. sphere (three/MeshBasicMaterial. #js {:vertexColors true :side three/BackSide})))
    {:sphere sphere :scene scene :generator (three/PMREMGenerator. renderer)}))

(defn- mirror-sky!
  "Gives smooth surfaces the sky of the hour to mirror, palest at the
  horizon. Paints it again only once the light has changed enough to see."
  [{:keys [^js scene mirror]} ^js renderer night {:keys [above horizon below]}]
  (let [;; Of the way from day to night.
        noticeable 0.04
        ;; Three.js's own 256 costs many times as much, and looks the same
        ;; for so plain a sky.
        pixels-across 64
        no-blur 0
        near 0.1
        far (* 2 sky-radius)
        {:keys [painted-at ^js target]} @mirror]
    (when-not (and target (< (abs (- night painted-at)) noticeable))
      (let [{:keys [^js sphere ^js generator] sky-scene :scene :as painting} (if target @mirror (new-mirror renderer))
            ^js places (.getAttribute sphere "position")
            ^js colors (.getAttribute sphere "color")
            ^js color (three/Color.)]
        (dotimes [index (.-count places)]
          (let [height (/ (.getY places index) sky-radius)]
            (.lerpColors color horizon (if (neg? height) below above) (js/Math.pow (abs height) 0.6))
            (.setXYZ colors index (.-r color) (.-g color) (.-b color))))
        (set! (.-needsUpdate colors) true)
        (let [^js painted (.fromScene generator sky-scene no-blur near far #js {:size pixels-across})]
          (set! (.-environment scene) (.-texture painted))
          (some-> target .dispose)
          (reset! mirror (assoc painting :painted-at night :target painted)))))))

(defn- new-stage []
  (let [^js scene (three/Scene.)
        ^js sun (three/DirectionalLight.)
        ^js sky (three/HemisphereLight.)
        shadow-side 2048]
    (driver-faults/cast-shadows! sun shadow-side)
    (.add scene sun (.-target sun) sky)
    {:scene scene
     :mirror (atom nil)
     :sun sun
     :sky sky
     :uniforms #js {:clearing #js {:value (three/Vector2. 0 0.001)}
                    :heldArea #js {:value (three/Vector4.)}
                    :heldDepth #js {:value (three/Vector2.)}
                    :litColor #js {:value (three/Vector3. 0.95 0.66 0.13)}}}))

(defn- light! [{sun-light :sun sky-light :sky :keys [^js scene] :as stage} renderer night]
  (let [{:keys [sun sun-strength sky ground sky-strength mirrored] :as light} (light-at night)
        ^js sun-light sun-light
        ^js sky-light sky-light]
    (.copy (.-color sun-light) sun)
    (set! (.-intensity sun-light) sun-strength)
    (.copy (.-color sky-light) sky)
    (.copy (.-groundColor sky-light) ground)
    (set! (.-intensity sky-light) sky-strength)
    (set! (.-environmentIntensity scene) mirrored)
    (mirror-sky! stage renderer night light)))

(defn- aim-sun!
  "Over the viewer's left shoulder, its shadows just wide enough for `box`."
  [{:keys [^js sun]} [[least-x least-y least-z] [most-x most-y most-z]]]
  (let [middle (three/Vector3. (* 0.5 (+ least-x most-x)) (* 0.5 (+ least-y most-y)) (* 0.5 (+ least-z most-z)))
        reach (* 0.5 (js/Math.hypot (- most-x least-x) (- most-y least-y) (- most-z least-z)))
        toward-sun (.normalize (three/Vector3. -0.62 0.6 0.55))
        ^js shadow (.-shadow sun)
        ^js view (.-camera shadow)
        texel (/ (* 2 reach) (.. shadow -mapSize -x))]
    (.copy (.. sun -target -position) middle)
    (.addScaledVector (.copy (.-position sun) middle) toward-sun (* 2 reach))
    (set! (.-left view) (- reach))
    (set! (.-right view) reach)
    (set! (.-top view) reach)
    (set! (.-bottom view) (- reach))
    (set! (.-near view) (* 0.5 reach))
    (set! (.-far view) (* 3.5 reach))
    (.updateProjectionMatrix view)
    (set! (.-normalBias shadow) (* 2 texel))))

;; A model and its parts

(defn- part-object
  "The scene's own thing a mesh belongs to: the nearest that names its code,
  or else that has a name."
  [^js mesh]
  (let [behind (take-while some? (iterate #(.-parent ^js %) mesh))
        has? (fn [note] (fn [^js thing] (some? (object/get (.-userData thing) note))))]
    (or (first (filter (has? "made_by") behind)) (first (filter (has? "name") behind)) mesh)))

(defn- part-notes [^js thing]
  (let [notes (.-userData thing)
        listed (fn [note] (let [value (object/get notes note)] (if (array? value) (mapv str value) [])))]
    {:name (or (object/get notes "name") (.-name thing) "")
     :made-by (listed "made_by")
     :shaped-by (listed "shaped_by")}))

(defn- box-of [meshes]
  (let [^js box (three/Box3.)]
    (doseq [^js mesh meshes] (.expandByObject box mesh))
    [(camera/vector-of (.-min box)) (camera/vector-of (.-max box))]))

(defn- parts-of
  "The parts of a loaded scene, each with its :meshes and :box."
  [^js root]
  (let [meshes #js []]
    (.traverse root (fn [^js thing] (when (.-isMesh thing) (.push meshes thing))))
    (->> (array-seq meshes)
         (group-by part-object)
         (map (fn [[thing own-meshes]] (assoc (part-notes thing) :meshes own-meshes :box (box-of own-meshes))))
         models/uniquely-named
         models/with-places)))

(defn- materials-of [^js mesh]
  (let [material (.-material mesh)]
    (if (array? material) (array-seq material) [material])))

(defn- glassy?
  "Like a thin beam or a pane, which the pointer goes through."
  [^js mesh]
  (let [least-solid 0.4]
    (every? #(< (.-opacity ^js %) least-solid) (materials-of mesh))))

(defn- heavy?
  "Too detailed to ask at each move of the pointer whether it is there."
  [^js mesh]
  (let [most-corners 150000
        ^js geometry (.-geometry mesh)
        corners (.-count (or (.-index geometry) (.getAttribute geometry "position")))
        ;; Asking a surface that changes its shape costs as much again for
        ;; each of its shapes.
        shape-count (count (.-morphTargetInfluences mesh))]
    (> (* corners (inc shape-count)) most-corners)))

(defn- adapted-material
  "A copy that steps aside for reading and can light up."
  [^js material uniforms own-uniforms ground?]
  (let [^js adapted (.clone material)
        glass? (.-transparent material)
        after (fn [text anchor addition] (string/replace-first text anchor (str anchor "\n" addition)))]
    (when ground?
      ;; Its rim fades into the sky, and it is not there from below.
      (set! (.-transparent adapted) true)
      (set! (.-side adapted) three/FrontSide))
    (set! (.-defines adapted) (js/Object.assign (if ground? #js {:GROUND ""} #js {})
                                                (when glass? #js {:GLASS ""})
                                                (.-defines adapted)))
    (set! (.-onBeforeCompile adapted)
          (fn [^js shader]
            (js/Object.assign (.-uniforms shader) uniforms own-uniforms)
            (set! (.-vertexShader shader)
                  (after (str shaders/model-vertex-declarations (.-vertexShader shader))
                         "#include <project_vertex>" shaders/model-vertex-end))
            (set! (.-fragmentShader shader)
                  (-> (str shaders/model-fragment-declarations (.-fragmentShader shader))
                      (after "#include <clipping_planes_fragment>" shaders/model-fragment-start)
                      (after "#include <opaque_fragment>" shaders/model-fragment-alpha)
                      (after "#include <colorspace_fragment>" shaders/model-fragment-end)))))
    (set! (.-customProgramCacheKey adapted) (fn [] (str "model-" ground? glass?)))
    adapted))

(defn- dress-part!
  "Returns the part with its own :lit uniform."
  [uniforms rim {:keys [meshes] :as part} ground?]
  (let [lit #js {:value 0}
        own-uniforms #js {:lit lit :groundRim rim}]
    (doseq [^js mesh meshes]
      (let [adapted (mapv #(adapted-material % uniforms own-uniforms ground?) (materials-of mesh))]
        (set! (.-material mesh) (if (array? (.-material mesh)) (into-array adapted) (first adapted)))
        (set! (.-castShadow mesh) (not (or ground? (some #(.-transparent ^js %) adapted))))
        (set! (.-receiveShadow mesh) true)))
    (assoc part :lit lit :ground? ground?)))

(defn- dispose! [^js root]
  (.traverse root (fn [^js thing]
                    (some-> (.-geometry thing) .dispose)
                    (when (.-material thing)
                      (doseq [^js material (materials-of thing)]
                        (doseq [value (js/Object.values material)
                                :when (and value (.-isTexture ^js value))]
                          (.dispose ^js value))
                        (.dispose material))))))

(defn- lamps-of
  "The model's own lights, as {:lamp :strength :reach} in meters."
  [^js root]
  (let [lamps #js []]
    (.traverse root (fn [^js thing] (when (or (.-isPointLight thing) (.-isSpotLight thing)) (.push lamps thing))))
    (mapv (fn [^js lamp] {:lamp lamp :strength (.-intensity lamp) :reach (.-distance lamp)}) lamps)))

(defn- scale-lamps!
  "They light as much of a larger model. Their light falls with the square
  of the distance."
  [lamps scale]
  (doseq [{:keys [^js lamp strength reach]} lamps]
    (set! (.-intensity lamp) (* scale scale strength))
    (set! (.-distance lamp) (* scale reach))))

(defn- clips-together
  "Those that can play at once, since no two move the same thing."
  [clips]
  (first (reduce (fn [[chosen moved] ^js clip]
                   (let [tracks (map #(.-name ^js %) (array-seq (.-tracks clip)))]
                     (if (some moved tracks)
                       [chosen moved]
                       [(conj chosen clip) (into moved tracks)])))
                 [[] #{}]
                 clips)))

(defn- shadows-move?
  "Whether the clips move something that casts a shadow, or bones, which
  move whatever hangs on them."
  [scene clips]
  (let [moved (fn [^js track] (three/PropertyBinding.findNode scene (.-nodeName (three/PropertyBinding.parseTrackName (.-name track)))))
        casting? (fn casting? [^js thing] (or (.-isBone thing) (.-castShadow thing) (some casting? (.-children thing))))]
    (boolean (some casting? (keep moved (mapcat #(.-tracks ^js %) clips))))))

(defn- built-model
  "From what the loader read, in meters around its origin."
  [{:keys [uniforms]} ^js loaded]
  (let [^js root (three/Group.)
        ^js scene (.-scene loaded)
        clips (clips-together (array-seq (.-animations loaded)))]
    (.add root scene)
    (.updateMatrixWorld root true)
    (let [found (parts-of root)
          solid (remove (fn [{:keys [meshes]}] (every? glassy? meshes)) found)
          ground? (models/ground-test (map :box solid))
          rim #js {:value (three/Vector3.)}
          parts (mapv #(dress-part! uniforms rim % (ground? (:box %))) found)
          asked-late? (fn [part mesh] (or (:ground? part) (heavy? mesh)))
          mixer (when (seq clips) (three/AnimationMixer. scene))]
      (doseq [clip clips] (.play (.clipAction mixer clip)))
      {:root root
       :lamps (lamps-of scene)
       :parts parts
       :part-of-mesh (into {} (for [part parts, mesh (:meshes part)] [mesh part]))
       ;; Those to ask when the pointer moves, and those only for a click.
       :asked (update-vals (group-by #(if (apply asked-late? %) :click :move)
                                     (for [part parts, mesh (:meshes part) :when (not (glassy? mesh))] [part mesh]))
                           #(into-array (map second %)))
       :mixer mixer
       :shadows-move? (shadows-move? scene clips)
       ;; A thin beam reaches far without taking room.
       :box (or (models/around (remove ground? (map :box solid))) (models/around (map :box found)))
       :ground-box (models/around (map :box (filter :ground? parts)))
       :rim rim})))

(defn- seat!
  "`seat` is as models/seats has it. The ground fades around its middle."
  [{:keys [^js root lamps ^js rim ground-box]} [x y z scale]]
  (when (not= scale (.. root -scale -x))
    (.setScalar (.-scale root) scale)
    (scale-lamps! lamps scale))
  (.set (.-position root) x y z)
  (when-let [[[least-x _ least-z] [most-x _ most-z]] ground-box]
    (.set (.-value rim)
          (+ x (* 0.5 scale (+ least-x most-x)))
          (+ z (* 0.5 scale (+ least-z most-z)))
          (* 0.5 scale (max (- most-x least-x) (- most-z least-z))))))

;; Coming and going

(defn- stage!
  "Made with the first model."
  [{:keys [state]}]
  (or (:stage @state)
      (:stage (swap! state assoc :stage (new-stage)))))

(defn- remove-model! [{:keys [state]} window-id]
  (when-let [{:keys [^js root]} (get-in @state [:models window-id])]
    (.removeFromParent root)
    (dispose! root)
    (swap! state update :models dissoc window-id)))

(defn- show-loaded!
  "In the place of the one before it, unless a later one is on its way."
  [{:keys [state] :as layer} window-id content loaded]
  (when (= content (get-in @state [:asked-for window-id]))
    (let [stage (stage! layer)
          seat (get-in @state [:models window-id :seat])
          model (built-model stage loaded)]
      (remove-model! layer window-id)
      (.add ^js (:scene stage) (:root model))
      (swap! state #(-> %
                        (assoc-in [:models window-id] (assoc model :seat seat))
                        (assoc :arrived? true :shadows-stale? true :lit nil))))))

(defn- load!
  "`problem!` takes what went wrong, in words."
  [layer window-id {:keys [url] :as content} problem!]
  (swap! (:state layer) assoc-in [:asked-for window-id] content)
  (let [failed! (fn [error]
                  (let [message (str (or (.-message error) error))]
                    (problem! (if (re-find #"(?i)draco|meshopt|ktx2" message)
                                "The model is compressed in a way CodeCloud can't read. Export it without compression."
                                (str "The model could not be read: " message)))))]
    (-> (js/fetch url #js {:cache "no-store"})
        (.then (fn [^js response]
                 (if (.-ok response)
                   (.arrayBuffer response)
                   (throw (js/Error. (str "status " (.-status response)))))))
        (.then (fn [bytes]
                 (.parse (GLTFLoader.) bytes (string/replace url #"[^/]*$" "")
                         (fn [loaded] (show-loaded! layer window-id content loaded))
                         failed!)))
        (.catch failed!))))

(defn- sync-models!
  "The last model stays while a new one can't be made."
  [{:keys [state] :as layer} {:keys [windows window-contents listed-models]} problem!]
  (let [wanted (into {} (comp (filter windows-state/model?) (map (juxt :id identity))) windows)]
    (doseq [window-id (keys (:asked-for @state))
            :when (not (contains? wanted window-id))]
      (remove-model! layer window-id)
      (swap! state update :asked-for dissoc window-id))
    (doseq [[window-id {:keys [source hidden?]}] wanted]
      (let [{:keys [url] :as content} (get window-contents window-id)
            {:keys [scale around?]} (get listed-models source)]
        (when (and url (not= content (get-in @state [:asked-for window-id])))
          (load! layer window-id content problem!))
        (when-let [{:keys [^js root]} (get-in @state [:models window-id])]
          (set! (.-visible root) (not hidden?))
          (swap! state update-in [:models window-id] assoc
                 :source source :scale scale :around? (boolean around?) :hidden? hidden?))))))

;; Places

(defn- standing-models [{:keys [state]}]
  (into [] (comp (remove (comp :hidden? val)) (map (fn [[window-id model]] (assoc model :id window-id))))
        (:models @state)))

(defn- homes
  "models/seats, worked out twice a second as the cloud settles."
  [{:keys [state]} app shown-models now]
  (let [{:keys [at inputs seats]} (:homes @state)
        now-inputs (mapv #(select-keys % [:id :box :around? :scale]) shown-models)
        refresh-milliseconds 500]
    (if (and at (< (- now at) refresh-milliseconds) (= inputs now-inputs))
      seats
      (let [computed (models/seats now-inputs (placement/box app))]
        (swap! state assoc :homes {:at now :inputs now-inputs :seats computed})
        computed))))

(defn- place-models!
  "Glides after the cloud as it changes shape. True while on the way."
  [{:keys [state] :as layer} app shown-models now elapsed]
  (let [home-of (homes layer app shown-models now)
        glide-rate 4
        ;; World units.
        near-enough 0.05]
    (reduce (fn [moving? {:keys [id seat] :as model}]
              (let [home (get home-of id)
                    next-seat (cond
                                (nil? seat) home
                                (every? #(< (abs %) near-enough) (map - home seat)) home
                                :else (mapv #(easing/approach %1 %2 glide-rate elapsed) seat home))]
                (when (not= seat next-seat)
                  (swap! state assoc-in [:models id :seat] next-seat)
                  (swap! state assoc :shadows-stale? true))
                (seat! model next-seat)
                (or moving? (not= home next-seat))))
            false
            shown-models)))

(defn- box-extents
  "[{:position :width :height}] for each upright edge of a box."
  [[[least-x least-y least-z] [most-x most-y most-z]]]
  (for [x [least-x most-x]
        z [least-z most-z]]
    {:position [x (* 0.5 (+ least-y most-y)) z] :width 0 :height (- most-y least-y)}))

(defn extents
  "[{:position :width :height}] of what a view of everything takes in. One
  around the cloud is its background."
  [layer]
  (mapcat (fn [{:keys [seat box]}] (box-extents (models/placed-box seat box)))
          (filter (fn [{:keys [seat around?]}] (and seat (not around?))) (standing-models layer))))

(defn- standing-box
  "Around a model that has its place, or nil."
  [layer window-id]
  (some (fn [{:keys [id seat box]}] (when (and seat (= window-id id)) (models/placed-box seat box)))
        (standing-models layer)))

(defn part-extents
  "{:extents :missing} of the parts with these names, or of the whole model
  without any. nil while it isn't there yet."
  [layer window-id part-names]
  (when-let [{:keys [seat box parts]} (some #(when (and (:seat %) (= window-id (:id %))) %) (standing-models layer))]
    (let [found (filter (comp part-names :name) parts)]
      {:extents (mapcat #(box-extents (models/placed-box seat %)) (if (seq found) (map :box found) [box]))
       :missing (remove (into #{} (map :name) found) part-names)})))

(defn screen-span
  "[left right] of a model on screen, or nil."
  [layer app window-id]
  (when-let [[least most] (standing-box layer window-id)]
    (let [across (for [x (map first [least most]), y (map second [least most]), z (map peek [least most])]
                   (first (camera/screen-point app [x y z])))]
      [(apply min across) (apply max across)])))

(defn- fly-now!
  "False when the model isn't there yet."
  [layer app window-id]
  (boolean
   (when-let [[least most :as box] (standing-box layer window-id)]
     (let [middle (mapv #(* 0.5 (+ %1 %2)) least most)]
       (camera/fly-to! app middle (camera/fitting-distance app middle (box-extents box)) 1.0)
       true))))

(defn fly-to!
  "Waits for a model without a place."
  [layer app window-id]
  (when-not (fly-now! layer app window-id)
    (swap! (:state layer) assoc :pending-flight window-id)))

(defn frame-with-next!
  "Shows everything once the next model stands, unless the viewer goes
  elsewhere first."
  [{:keys [state]}]
  (swap! state assoc :framing-asked-at (js/performance.now)))

(defn framing-due?
  "True once, when the model that a framing waited for stands."
  [{:keys [state] :as layer} app]
  (when-let [asked-at (when (seq (extents layer)) (:framing-asked-at @state))]
    (swap! state dissoc :framing-asked-at)
    (< (:last-interaction @(:frame app) 0) asked-at)))

;; Making room for reading

(defn- held-page
  "{:page :share}, the page the viewer reads or edits and how far the rest
  steps aside for it, or nil, as on a slide."
  [app]
  (when-not (:lit-parts app)
    (let [{:keys [examined-id lifts]} @(:frame app)
          {:keys [editing]} @(:state app)
          page-of #(some->> % (pages/page-of (:page-layer app)))]
      (if-let [held (page-of (or (get-in lifts [:page :id]) (:namespace-id editing)))]
        {:page held :share 1}
        (when-let [examined (page-of examined-id)]
          {:page examined
           :share (opacity/holding-pivot examined {:focus-distance (navigation/distance (:controller app))
                                                   :viewport (camera/viewport app)})})))))

(defn- step-aside!
  "What is near the eye gives way as pages do, and whatever is before the
  page in hand clears its place."
  [{:keys [state]} app]
  (let [focus-distance (navigation/distance (:controller app))
        ;; Shares of the way to where the camera looks.
        [gone-share whole-share] [0.22 0.55]
        nearer-share 0.97
        pixel-ratio (.getPixelRatio ^js (:renderer app))
        {{:keys [screen-x screen-y half-width-pixels half-height-pixels depth on-screen?]} :page :keys [share]} (held-page app)
        held? (and on-screen? (pos? (or share 0)))
        ^js uniforms (:uniforms (:stage @state))]
    (.set (.. uniforms -clearing -value) (* gone-share focus-distance) (* whole-share focus-distance))
    (if held?
      (do (.set (.. uniforms -heldArea -value)
                (* pixel-ratio screen-x) (* pixel-ratio (- (camera/viewport-height app) screen-y))
                (* pixel-ratio half-width-pixels) (* pixel-ratio half-height-pixels))
          (.set (.. uniforms -heldDepth -value) (* nearer-share depth) share))
      (.set (.. uniforms -heldDepth -value) 0 0))))

(defn- stepped-aside?
  "The pointer goes through what isn't drawn."
  [{:keys [state]} ^js camera ^js forward ^js point {:keys [x y]} pixel-ratio]
  (let [^js uniforms (:uniforms (:stage @state))
        depth (camera/depth-along camera forward (camera/vector-of point))
        ^js clearing (.. uniforms -clearing -value)
        ^js area (.. uniforms -heldArea -value)
        ^js held (.. uniforms -heldDepth -value)
        half 0.5]
    (or (< depth (* half (+ (.-x clearing) (.-y clearing))))
        (and (< depth (.-x held))
             (> (.-y held) half)
             (< (abs (- (* pixel-ratio x) (.-x area))) (.-z area))
             (< (abs (- (* pixel-ratio y) (.-y area))) (.-w area))))))

;; Pointing at parts

(defn- part-hit [{:keys [id source]} {:keys [made-by place ground?] part-name :name} distance ^js point]
  {:kind :part
   :id [id part-name]
   :part {:window-id id :name part-name}
   :source source
   :place place
   :made-by made-by
   :ground? ground?
   :distance distance
   :point (camera/vector-of point)})

(defn- nearest-part [layer app ^js raycaster asked-at]
  (when-let [standing (seq (filter :seat (standing-models layer)))]
    (let [camera (:camera app)
          {:keys [forward]} (camera/basis app)
          pixel-ratio (.getPixelRatio ^js (:renderer app))
          {:keys [height]} (camera/viewport app)
          {:keys [x y]} (:pointer @(:frame app))
          pointer {:x x :y (- height y)}
          hits (keep (fn [{:keys [part-of-mesh asked] :as model}]
                       (some (fn [^js found]
                               (when-not (stepped-aside? layer camera forward (.-point found) pointer pixel-ratio)
                                 (part-hit model (get part-of-mesh (.-object found)) (.-distance found) (.-point found))))
                             (.intersectObjects raycaster (get asked asked-at #js []) false)))
                     standing)]
      (when (seq hits)
        (apply min-key :distance hits)))))

(defn hit
  "The part under the pointer, as {:kind :part :id :part :source :place
  :made-by :ground? :distance :point}, or nil. `:part` is what :click-part
  takes."
  [layer app raycaster]
  (nearest-part layer app raycaster :move))

(defn hit-by-click
  "As `hit`, of what is too costly to ask as the pointer moves: the ground
  the rest stands on, and detailed parts."
  [layer app raycaster]
  (nearest-part layer app raycaster :click))

;; Parts and the lines that made them

(defn- pointed-line
  "{:path :line} at the caret, or else under the pointer. A model is of the
  code as it is now."
  [app]
  (let [{:keys [editing] :as state} @(:state app)
        {:keys [hover]} @(:frame app)
        buffer (shown/edited-buffer state)]
    (cond
      (shown/history? state) nil
      (and editing buffer) {:path (:path editing) :line (inc (first (:caret buffer)))}
      (= :code (:kind hover)) (select-keys (:origin hover) [:path :line]))))

(defn- pointed-part
  "Under the pointer, or else the one chosen."
  [app]
  (let [{:keys [hover]} @(:frame app)]
    (if (= :part (:kind hover)) (:part hover) (:chosen-part @(:state app)))))

(defn- light-parts!
  "Those chosen or pointed at, and those the line in hand made, or on a
  slide its :lit-parts. Returns the part whose lines to mark."
  [{:keys [state]} {:keys [lit-parts] :as app} shown-models]
  (let [inputs (if lit-parts
                 [nil lit-parts nil]
                 [(pointed-part app) (some-> (:chosen-part @(:state app)) vector) (pointed-line app)])
        {:keys [lit]} @state]
    (when (not= inputs (:inputs lit))
      (let [[pointed chosen line] inputs]
        (doseq [{:keys [id parts]} shown-models
                :let [made (if line (models/parts-of-line parts line) #{})
                      named (into made (keep #(when (= id (:window-id %)) (:name %))) (cons pointed chosen))]
                {part-name :name :keys [^js lit]} parts]
          (set! (.-value lit) (if (contains? named part-name) 1 0)))
        (swap! state assoc :lit
               {:inputs inputs
                :marked (some (fn [{:keys [id parts]}]
                                (when (= id (:window-id pointed))
                                  (some #(when (= (:name pointed) (:name %)) %) parts)))
                              shown-models)})))
    (:marked (:lit @state))))

(defn- mark-lines!
  "A band behind each line that made the part, strongest behind the one that
  tells most."
  [{:keys [marks]} app {:keys [made-by] telling :place :as part} theme-key]
  (let [placed (when (and part (not (shown/history? @(:state app))))
                 (for [{:keys [path line] :as place} (distinct (keep models/place made-by))
                       page-object (pages/pages-with (:page-layer app) path)
                       :when (and (:on-screen? page-object)
                                  (page/origin-panel-line (:files (:visual page-object)) path line))]
                   [page-object path line (if (= place telling) 0.5 0.16)]))
        rgb (color/oklch->rgb (palette/color-of theme-key :inspect-glow))
        ;; A band stays this tall when code is too far away to read.
        least-pixels 3]
    (doseq [[index [{:keys [^js group visual opacity pixels-per-unit] :as page-object} path line strength]] (map-indexed vector placed)]
      (let [^js mesh (planes/pooled-mesh! marks index)
            {:keys [character-width code-characters]} (:geometry visual)
            [left y] (pages/line-local-point page-object path line)
            width (* character-width code-characters)]
        (planes/adopt! group mesh)
        (.set (.-position mesh) (+ left (* 0.5 width)) y 0.012)
        (.set (.-scale mesh) width (max 1 (/ least-pixels (max 0.01 pixels-per-unit))) 1)
        (planes/set-color! mesh rgb (* strength opacity))))
    (doseq [^js mesh (drop (count placed) @marks)]
      (set! (.-visible mesh) false))))

;; Each frame

(defn- keep-depths-apart!
  "Depth has only so many steps. A nearest distance that grows with the
  view keeps far surfaces from flickering through each other."
  [{:keys [^js camera controller]}]
  (let [least-near 0.5
        near-share 0.004
        near (max least-near (* near-share (navigation/distance controller)))
        enough 0.1]
    (when (> (abs (- near (.-near camera))) (* enough (.-near camera)))
      (set! (.-near camera) near)
      (.updateProjectionMatrix camera))))

(defn update-models!
  "True when the cloud should draw at once again."
  [{:keys [state] :as layer} app {:keys [elapsed motion night theme-key] clock :time} now problem!]
  (sync-models! layer @(:state app) problem!)
  (let [shown-models (standing-models layer)
        arrived? (:arrived? @state)]
    (mark-lines! layer app (light-parts! layer app shown-models) theme-key)
    (when (and (seq shown-models) (placement/ready? app))
      (light! (:stage @state) (:renderer app) night)
      (keep-depths-apart! app)
      (doseq [{:keys [^js mixer]} shown-models :when mixer]
        (.setTime mixer clock))
      (let [moving? (place-models! layer app shown-models now elapsed)
            standing (standing-models layer)]
        (when (and (pos? motion) (some :shadows-move? standing))
          (swap! state assoc :shadows-stale? true))
        (when (:shadows-stale? @state)
          (aim-sun! (:stage @state) (models/around (map #(models/placed-box (:seat %) (:box %)) standing))))
        (when arrived?
          (swap! state dissoc :arrived?)
          (when-let [window-id (:pending-flight @state)]
            (when (fly-now! layer app window-id)
              (swap! state dissoc :pending-flight))))
        (step-aside! layer app)
        (or moving? arrived?)))))

(defn animated?
  "Something of a model in the cloud moves."
  [layer]
  (boolean (some :mixer (standing-models layer))))

(defn draw-again!
  "After a crash of the graphics, which loses the shadows and the mirrored sky."
  [{:keys [state]}]
  (swap! state assoc :shadows-stale? true)
  (some-> (:stage @state) :mirror (reset! nil)))

(defn render!
  "Leaves its depth for the cloud."
  [{:keys [state] :as layer} app]
  (when (some :seat (standing-models layer))
    (let [^js renderer (:renderer app)
          ^js shadows (.-shadowMap renderer)
          ^js scene (:scene (:stage @state))]
      (set! (.-enabled shadows) true)
      (set! (.-autoUpdate shadows) false)
      (set! (.-needsUpdate shadows) (boolean (:shadows-stale? @state)))
      (swap! state dissoc :shadows-stale?)
      (set! (.-toneMapping renderer) three/ACESFilmicToneMapping)
      (.render renderer scene (:camera app))
      (set! (.-toneMapping renderer) three/NoToneMapping))))
