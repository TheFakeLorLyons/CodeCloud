(ns codecloud.render.planes
  "Flat geometry the views share."
  (:require ["three" :as three]))

(defonce unit-plane (three/PlaneGeometry. 1 1))

(defn overlay-mesh
  "Drawn over a page's text. Unseen until given an opacity."
  []
  (let [^js mesh (three/Mesh. unit-plane (three/MeshBasicMaterial. #js {:transparent true :depthTest false
                                                                         :depthWrite false :opacity 0}))]
    (set! (.-renderOrder mesh) 2)
    mesh))

(defn pooled-mesh!
  "`pool` is an atom holding a vector. Calls `make` when it holds too few."
  ([pool index] (pooled-mesh! pool index overlay-mesh))
  ([pool index make]
   (or (get @pool index)
       (let [mesh (make)]
         (swap! pool conj mesh)
         mesh))))

(defn adopt! [^js group ^js mesh]
  (when-not (identical? group (.-parent mesh))
    (when-let [^js parent (.-parent mesh)] (.remove parent mesh))
    (.add group mesh)))

(defn set-color!
  "Hidden when all but transparent."
  [^js mesh [red green blue] opacity]
  (let [^js material (.-material mesh)]
    (.setRGB (.-color material) red green blue three/SRGBColorSpace)
    (set! (.-opacity material) opacity)
    (set! (.-visible mesh) (> opacity 0.003))))

(defn dynamic-attribute
  "Rewritten every frame."
  [attribute-class item-size item-count]
  (let [^js attribute (new attribute-class (js/Float32Array. (* item-size item-count)) item-size)]
    (.setUsage attribute three/DynamicDrawUsage)
    attribute))
