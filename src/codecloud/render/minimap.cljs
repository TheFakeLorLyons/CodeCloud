(ns codecloud.render.minimap
  "Tables of a page's colored code runs for its minimap shader. Each panel
  line takes seventeen RGBA slots, its runs, its code's extent, and its
  change marks, and each texture row holds sixteen lines."
  (:require ["three" :as three]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]))

(def ^:private runs-per-line 15)

(def ^:private extent-slot runs-per-line)

(def ^:private marks-slot (inc extent-slot))

(def ^:private slots-per-line (inc marks-slot))

(def ^:private lines-per-texture-row 16)

(defn- write-texel!
  ([data index red green blue] (write-texel! data index red green blue 255))
  ([^js data index red green blue alpha]
   (let [byte-cap 255]
     (aset data index (min byte-cap red))
     (aset data (+ index 1) (min byte-cap green))
     (aset data (+ index 2) (min byte-cap blue))
     (aset data (+ index 3) (min byte-cap alpha)))))

(def ^:private kind-numbers
  (zipmap line-marks/kinds (iterate inc 1)))

(defn- write-line!
  "Writes one panel line's colored runs, each [start length kind], then
  where its code starts and ends, then its marks: the kind of its box, the
  kinds of its seams above and below, four apart, and where its changed
  characters start and end."
  [data table-width line-index runs {:keys [change change-span gap-before gap-after]}]
  (let [row (quot line-index lines-per-texture-row)
        slot-base (* slots-per-line (mod line-index lines-per-texture-row))
        texel-index (fn [slot] (* 4 (+ (* row table-width) slot-base slot)))
        seam-kinds-apart 4]
    (doseq [[slot [start length kind-index]] (map-indexed vector runs)]
      (write-texel! data (texel-index slot) start length kind-index))
    (when (seq runs)
      (let [[first-start] (first runs)
            [last-start last-length] (peek runs)]
        (write-texel! data (texel-index extent-slot) first-start (+ last-start last-length) 0)))
    (when (or change gap-before gap-after)
      (let [[span-start span-end] change-span]
        (write-texel! data (texel-index marks-slot)
                      (get kind-numbers change 0)
                      (+ (get kind-numbers gap-before 0) (* seam-kinds-apart (get kind-numbers gap-after 0)))
                      (or span-start 0)
                      (or span-end 0))))))

(defn- data-texture
  "Texture of RGBA bytes that the shader reads texel by texel."
  [data width height]
  (let [^js texture (three/DataTexture. data width height three/RGBAFormat three/UnsignedByteType)]
    (set! (.-magFilter texture) three/NearestFilter)
    (set! (.-minFilter texture) three/NearestFilter)
    (set! (.-generateMipmaps texture) false)
    (set! (.-needsUpdate texture) true)
    texture))

(defn table
  "{:texture :size} for highlighted `lines`, cut at `code-characters`.
  `line-count` covers the page, whose lines past `lines` stay empty."
  [lines line-count code-characters]
  (let [line-count (max 1 line-count (count lines))
        width (* slots-per-line lines-per-texture-row)
        height (js/Math.ceil (/ line-count lines-per-texture-row))
        data (js/Uint8Array. (* 4 width height))]
    (doseq [[line-index {:keys [tokens] :as line}] (map-indexed vector lines)]
      (write-line! data width line-index (highlight/line-runs tokens code-characters runs-per-line) line))
    {:texture (data-texture data width height) :size [width height]}))

(defn release! [{:keys [^js texture]}]
  (when texture (.dispose texture)))

(defn empty-texture
  "A one-texel texture for pages without a table yet."
  []
  (let [^js texture (three/DataTexture. (js/Uint8Array. 4) 1 1 three/RGBAFormat three/UnsignedByteType)]
    (set! (.-needsUpdate texture) true)
    texture))
