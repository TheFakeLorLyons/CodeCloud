(ns codecloud.render.planes
  "Flat geometry the views share: the unit square every flat mesh scales
  to its size, the transparent rectangles drawn over a page's text, kept
  in pools, and buffer attributes rewritten every frame."
  (:require ["three" :as three]))

(defonce unit-plane (three/PlaneGeometry. 1 1))

(defn overlay-mesh
  "A rectangle drawn over the page's text, unseen until given an opacity."
  []
  (let [^js mesh (three/Mesh. unit-plane (three/MeshBasicMaterial. #js {:transparent true :depthTest false
                                                                         :depthWrite false :opacity 0}))]
    (set! (.-renderOrder mesh) 2)
    mesh))

(defn pooled-mesh!
  "The `index`th mesh of `pool`, an atom holding a vector, made by `make`,
  an overlay mesh unless given, when the pool holds fewer."
  ([pool index] (pooled-mesh! pool index overlay-mesh))
  ([pool index make]
   (or (get @pool index)
       (let [mesh (make)]
         (swap! pool conj mesh)
         mesh))))

(defn adopt!
  "Moves `mesh` into `group` unless it is there already."
  [^js group ^js mesh]
  (when-not (identical? group (.-parent mesh))
    (when-let [^js parent (.-parent mesh)] (.remove parent mesh))
    (.add group mesh)))

(defn set-color!
  "Colors `mesh` at `opacity`, hidden while all but transparent."
  [^js mesh [red green blue] opacity]
  (let [^js material (.-material mesh)]
    (.setRGB (.-color material) red green blue three/SRGBColorSpace)
    (set! (.-opacity material) opacity)
    (set! (.-visible mesh) (> opacity 0.003))))

(defn dynamic-attribute
  "A buffer attribute of `attribute-class` holding `item-size` numbers for
  each of `item-count` items, rewritten every frame."
  [attribute-class item-size item-count]
  (let [^js attribute (new attribute-class (js/Float32Array. (* item-size item-count)) item-size)]
    (.setUsage attribute three/DynamicDrawUsage)
    attribute))
