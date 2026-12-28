(ns codecloud.render.folders
  "Folder clouds, one mesh of puffs that follow the pages. Light
  environments draw flat discs or nothing."
  (:require ["three" :as three]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.layout :as layout]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.sky-state :as sky-state]
            [codecloud.render.planes :as planes]
            [codecloud.render.shaders :as shaders]))

(def ^:private puff-attributes
  "Name and size of what holds one value per puff."
  {"puffCenter" 3
   "position" 3
   "puffSize" 1
   "puffSeed" 1
   "puffAlpha" 1
   "puffLight" 3
   "puffShade" 3
   "cloudFrame" 4})

(defn- folder-material []
  (three/ShaderMaterial.
   #js {:vertexShader shaders/folder-puff-vertex
        :fragmentShader shaders/folder-puff-fragment
        :transparent true
        :depthWrite false
        :depthTest false
        :uniforms #js {:time #js {:value 0.0}
                       :motion #js {:value 1.0}
                       :plain #js {:value 0.0}}}))

(defn create-layer [^js scene]
  {:scene scene
   :material (folder-material)
   :drawn (atom {:mesh nil :capacity 0 :written nil :extents {} :tints {}})})

(defn- puff-geometry [puff-capacity]
  (let [vertex-count (* 4 puff-capacity)
        corners (js/Float32Array. (* 2 vertex-count))
        indices (js/Uint32Array. (* 6 puff-capacity))
        ^js geometry (three/BufferGeometry.)
        corner-offsets [[-1 -1] [1 -1] [1 1] [-1 1]]]
    (dotimes [puff puff-capacity]
      (doseq [[corner-index [corner-x corner-y]] (map-indexed vector corner-offsets)]
        (let [vertex (+ (* 4 puff) corner-index)]
          (aset corners (* 2 vertex) corner-x)
          (aset corners (inc (* 2 vertex)) corner-y)))
      (doseq [[slot corner-index] (map-indexed vector [0 1 2 0 2 3])]
        (aset indices (+ (* 6 puff) slot) (+ (* 4 puff) corner-index))))
    (doseq [[attribute-name item-size] puff-attributes]
      (.setAttribute geometry attribute-name (planes/dynamic-attribute three/BufferAttribute item-size vertex-count)))
    (.setAttribute geometry "corner" (three/BufferAttribute. corners 2))
    (.setIndex geometry (three/BufferAttribute. indices 1))
    geometry))

(defn- seeded [text salt]
  (layout/unit-random (str text ":" salt)))

(def ^:private member-puff-shape
  "Worked out once per page, so it never changes."
  (memoize (fn [id]
             {:jitter [(- (seeded id "x") 0.5) (- (seeded id "y") 0.5) (- (seeded id "z") 0.5)]
              :size (+ 1.55 (* 0.3 (seeded id "size")))
              :seed (seeded id "seed")})))

(def ^:private billow-shape
  "Spread over a slightly flat sphere by the golden angle."
  (memoize (fn [path billow billow-count]
             (let [golden-angle (* js/Math.PI (- 3 (js/Math.sqrt 5)))
                   height-share 0.8
                   rise-jitter 0.3
                   rise (- 1 (/ (* 2 (+ billow 0.5)) billow-count))
                   around (js/Math.sqrt (- 1 (* rise rise)))
                   turn (+ (* golden-angle billow) (* 2 js/Math.PI (seeded path "turn")))
                   jittered-rise (+ rise (* rise-jitter (- (seeded path (str "lift" billow)) 0.5)))]
               {:direction [(* around (js/Math.cos turn))
                            (* height-share jittered-rise)
                            (* around (js/Math.sin turn))]
                :size (+ 0.3 (* 0.14 (seeded path (str "size" billow))))
                :seed (seeded path (str "seed" billow))}))))

(defn folder-extent
  "`members` are {:position :radius}."
  [members]
  (let [member-count (count members)
        [total-x total-y total-z] (reduce (fn [[sum-x sum-y sum-z] {[x y z] :position}]
                                            [(+ sum-x x) (+ sum-y y) (+ sum-z z)])
                                          [0 0 0]
                                          members)
        center-x (/ total-x member-count)
        center-y (/ total-y member-count)
        center-z (/ total-z member-count)
        least-radius 1]
    {:center [center-x center-y center-z]
     :radius (reduce (fn [largest {[x y z] :position :keys [radius]}]
                       (max largest (+ radius (js/Math.hypot (- x center-x) (- y center-y) (- z center-z)))))
                     least-radius
                     members)}))

(defn- folder-puffs
  "One in the middle, billows around the rim, and one behind each page."
  [path members {:keys [center radius]} alpha]
  (let [presence (reduce max 0 (map :presence members))
        [center-x center-y center-z] center
        member-puffs (map (fn [{:keys [id position presence] page-radius :radius}]
                            (let [{[jitter-x jitter-y jitter-z] :jitter size :size seed :seed} (member-puff-shape id)]
                              {:center [(+ (nth position 0) (* 0.3 page-radius jitter-x))
                                        (+ (nth position 1) (* 0.2 page-radius jitter-y))
                                        (+ (nth position 2) (* 0.3 page-radius jitter-z))]
                               :size (* page-radius size)
                               :seed seed
                               :alpha (* alpha presence)}))
                          members)
        least-billows 9
        most-billows 18
        billow-count (min most-billows (+ least-billows (count members)))
        rim-reach 0.62
        rim-puffs (map (fn [billow]
                         (let [{[direction-x direction-y direction-z] :direction size :size seed :seed}
                               (billow-shape path billow billow-count)
                               reach (* rim-reach radius)]
                           {:center [(+ center-x (* reach direction-x))
                                     (+ center-y (* reach direction-y))
                                     (+ center-z (* reach direction-z))]
                            :size (* radius size)
                            :seed seed
                            :alpha (* 0.85 alpha presence)}))
                       (range billow-count))
        core-puff {:center center
                   :size (* 0.75 radius)
                   :seed (seeded path "core")
                   :alpha (* 0.8 alpha presence)}]
    (concat [core-puff] rim-puffs member-puffs)))

(defn- disc-puff [path members {:keys [center radius]} alpha]
  (let [reach 1.12
        disc-share 0.5
        presence (reduce max 0 (map :presence members))]
    {:center center
     :size (* reach radius)
     :seed (seeded path "core")
     :alpha (* disc-share alpha presence)}))

(def ^:private dusk-rgb
  {:light (color/oklch->rgb (palette/color-of :dusk :cloud))
   :shade (color/oklch->rgb (palette/color-of :dusk :cloud-shade))})

(defn- cloud-colors
  "Kept until the folder's hue or tint changes."
  [{:keys [drawn]} path hue tint night]
  (let [{remembered :tinted colors :colors} (get-in @drawn [:tints path])
        colors (if (and colors (= [hue tint] remembered))
                 colors
                 (let [computed (palette/folder-cloud-rgb hue tint)]
                   (swap! drawn assoc-in [:tints path] {:tinted [hue tint] :colors computed})
                   computed))
        dusk (sky-state/dusk-amount night)
        ;; Sunset lights a cloud warm and shades it mauve, but never hides its
        ;; folder's color.
        dusk-share 0.4]
    {:light (palette/mix-rgb (palette/mix-rgb (get-in colors [:day :light]) (get-in colors [:night :light]) night)
                             (get dusk-rgb :light)
                             (* dusk-share dusk))
     :shade (palette/mix-rgb (palette/mix-rgb (get-in colors [:day :shade]) (get-in colors [:night :shade]) night)
                             (get dusk-rgb :shade)
                             (* dusk-share dusk))}))

(defn- ensure-capacity! [{:keys [^js scene ^js material drawn]} puff-count]
  (when (> puff-count (:capacity @drawn))
    (let [smallest-capacity 64
          new-capacity (max smallest-capacity (* 2 puff-count))]
      (when-let [^js previous (:mesh @drawn)]
        (.remove scene previous)
        (.dispose (.-geometry previous)))
      (let [^js puff-mesh (three/Mesh. (puff-geometry new-capacity) material)]
        (set! (.-frustumCulled puff-mesh) false)
        (set! (.-renderOrder puff-mesh) -1)
        (.add scene puff-mesh)
        (swap! drawn assoc :mesh puff-mesh :capacity new-capacity)))))

(defn- folder-clouds [layer folders tint night]
  (into []
        (keep (fn [[path {:keys [members emphasis hue]}]]
                (when (seq members)
                  {:path path
                   :members members
                   :emphasis emphasis
                   :colors (cloud-colors layer path hue tint night)
                   :extent (folder-extent members)})))
        folders))

(defn- cloud-alpha [night presence]
  (let [day-alpha 0.92
        night-alpha 0.6]
    (* (or presence 1) (+ day-alpha (* night (- night-alpha day-alpha))))))

(defn- write-corners! [^js vertex-array puff-index values]
  (let [item-size (count values)
        first-vertex (* 4 puff-index)]
    (dotimes [corner 4]
      (let [base (* item-size (+ first-vertex corner))]
        (dotimes [slot item-size]
          (aset vertex-array (+ base slot) (nth values slot)))))))

(defn- write-puffs! [^js geometry clouds]
  (let [array-of (fn [attribute-name] (.-array (.getAttribute geometry attribute-name)))
        centers (array-of "puffCenter")
        positions (array-of "position")
        sizes (array-of "puffSize")
        seeds (array-of "puffSeed")
        alphas (array-of "puffAlpha")
        lights (array-of "puffLight")
        shades (array-of "puffShade")
        frames (array-of "cloudFrame")
        puff-count (reduce (fn [puff-index {:keys [puffs colors extent]}]
                             (let [{:keys [light shade]} colors
                                   [cloud-x cloud-y cloud-z] (:center extent)
                                   cloud-frame [cloud-x cloud-y cloud-z (:radius extent)]]
                               (reduce (fn [index {:keys [center size seed alpha]}]
                                         (write-corners! centers index center)
                                         (write-corners! positions index center)
                                         (write-corners! sizes index [size])
                                         (write-corners! seeds index [seed])
                                         (write-corners! alphas index [alpha])
                                         (write-corners! lights index light)
                                         (write-corners! shades index shade)
                                         (write-corners! frames index cloud-frame)
                                         (inc index))
                                       puff-index
                                       puffs)))
                           0
                           clouds)]
    (doseq [attribute-name (keys puff-attributes)]
      (set! (.-needsUpdate (.getAttribute geometry attribute-name)) true))
    (.setDrawRange geometry 0 (* 6 puff-count))))

(defn- write-clouds!
  "Returns {path {:center :radius}}."
  [{:keys [drawn] :as layer} folders {:keys [tint presence night look]}]
  (let [base-alpha (cloud-alpha night presence)
        ;; Still faintly there when dimmed.
        least-emphasis 0.35
        puffs-of (fn [{:keys [path members extent emphasis]}]
                   (let [alpha (* base-alpha (max least-emphasis emphasis))]
                     (case look
                       :none []
                       :discs [(disc-puff path members extent alpha)]
                       (vec (folder-puffs path members extent alpha)))))
        clouds (mapv #(assoc % :puffs (puffs-of %)) (folder-clouds layer folders tint night))]
    (ensure-capacity! layer (reduce + 0 (map (comp count :puffs) clouds)))
    (when-let [^js puff-mesh (:mesh @drawn)]
      (write-puffs! (.-geometry puff-mesh) clouds))
    (into {} (map (juxt :path :extent)) clouds)))

(defn update-folders!
  "Returns {path {:center :radius}}. Writes only when the sky or
  `pages-key` changes, which stands for the pages and their places."
  [{:keys [^js material drawn] :as layer} {:keys [folders-of pages-key tint presence night motion look] clock :time :as shown}]
  (let [written-key [pages-key tint presence night look]
        ^js uniforms (.-uniforms material)]
    (when (not= written-key (:written @drawn))
      (let [extents (write-clouds! layer (folders-of) shown)]
        (swap! drawn assoc :written written-key :extents extents)))
    (set! (.-value (.-time uniforms)) clock)
    (set! (.-value (.-motion uniforms)) motion)
    (set! (.-value (.-plain uniforms)) (if (= :discs look) 1.0 0.0))
    (:extents @drawn)))
