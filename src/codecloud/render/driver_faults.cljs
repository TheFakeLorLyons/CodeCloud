(ns codecloud.render.driver-faults
  "Two things that VMware's virtual graphics card gets wrong, made so that
  it doesn't. Every browser job watches for others made elsewhere, with
  test/e2e/drawing_watch.js."
  (:require ["three" :as three]))

(defn shared-instances
  "A buffer that several attributes share, rewritten every frame. With room
  for only one instance, the card reads one attribute in another's place."
  [vector-size capacity]
  (let [fewest-instances 2
        ^js buffer (three/InstancedInterleavedBuffer. (js/Float32Array. (* vector-size (max fewest-instances capacity)))
                                                      vector-size)]
    (.setUsage buffer three/DynamicDrawUsage)
    buffer))

(defn cast-shadows!
  "Every light that casts shadows needs this, be it a sun or a spotlight.
  three.js would keep them in a depth texture without a stencil, on which
  the card crashes."
  [^js light side]
  (let [^js target (three/WebGLRenderTarget. side side #js {:stencilBuffer true})
        ^js depths (three/DepthTexture. side side three/UnsignedInt248Type)
        ^js shadow (.-shadow light)]
    (set! (.-format depths) three/DepthStencilFormat)
    (set! (.-compareFunction depths) three/LessEqualCompare)
    (set! (.-minFilter depths) three/LinearFilter)
    (set! (.-magFilter depths) three/LinearFilter)
    (set! (.-depthTexture target) depths)
    (.set (.-mapSize shadow) side side)
    (set! (.-map shadow) target)
    (set! (.-castShadow light) true)))
