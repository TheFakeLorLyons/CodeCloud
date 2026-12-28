(ns codecloud.render.text
  "Text drawn to canvases for textures: tiles of code, name bands, and large names."
  (:require ["three" :as three]
            [clojure.string :as string]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.palette :as palette]))

(def label-font-family "\"Recursive\", \"Segoe UI Variable Text\", \"Segoe UI\", system-ui, sans-serif")

(def ^:private default-code-font-family
  "\"Cascadia Code\", \"Cascadia Mono\", Consolas, \"DejaVu Sans Mono\", \"Courier New\", monospace")

(def tile-lines
  "Lines of code in one tile."
  32)

(defn code-font-family [font-family]
  (if (string/blank? font-family)
    default-code-font-family
    (str font-family ", " default-code-font-family)))

(defn- canvas [width height]
  (let [^js element (js/document.createElement "canvas")]
    (set! (.-width element) (max 1 (js/Math.ceil width)))
    (set! (.-height element) (max 1 (js/Math.ceil height)))
    element))

(defn- texture-from-canvas [^js source-canvas]
  (let [^js texture (three/CanvasTexture. source-canvas)]
    (set! (.-colorSpace texture) three/SRGBColorSpace)
    (set! (.-anisotropy texture) 4)
    texture))

(defonce ^:private measuring-context
  (delay (.getContext (canvas 1 1) "2d")))

(defn- text-width [font text]
  (let [^js context @measuring-context]
    (set! (.-font context) font)
    (.-width (.measureText context text))))

(defonce ^:private advances (atom {}))

(defn- measured-advance
  "Kept once the font has loaded."
  [font]
  (or (get @advances font)
      (let [sample-length 40
            advance (/ (text-width font (apply str (repeat sample-length "M"))) sample-length)]
        (when (.check (.-fonts js/document) font)
          (swap! advances assoc font advance))
        advance)))

(defn character-width
  "In editor lines."
  [{:keys [family size line-pixels]}]
  (let [reference-size 64
        advance (measured-advance (str reference-size "px " (code-font-family family)))]
    (/ (* advance (/ size reference-size)) line-pixels)))

(defn- code-font [{:keys [family size line-pixels]} level weight]
  (str weight " " (* level (/ size line-pixels)) "px " (code-font-family family)))

(defn- visible-runs
  "[[kind text column depth]], tabs expanded, ending in an ellipsis when too wide."
  [tokens code-characters depth]
  (loop [remaining tokens
         column 0
         depth depth
         kept []]
    (if-let [[kind text :as token] (first remaining)]
      (let [shown (source/expand-tabs text column)
            room (- code-characters column)
            [token-depth next-depth] (highlight/bracket-step depth token)]
        (cond
          (<= (count shown) room) (recur (rest remaining) (+ column (count shown)) next-depth
                                         (conj kept [kind shown column token-depth]))
          (pos? room) (conj kept [kind (str (subs shown 0 (max 0 (dec room))) "…") column token-depth])
          :else kept))
      kept)))

(defn- draw-marks!
  "The boxes and seams behind changed lines."
  [^js context {:keys [change change-span gap-before gap-after]} theme-name {:keys [code-left right top level advance]}]
  (let [{:keys [box characters seam]} (get line-marks/strengths theme-name)
        seam-height (max 1 (* 0.14 level))
        fill! (fn [kind strength left rectangle-top width height]
                (set! (.-globalAlpha context) strength)
                (set! (.-fillStyle context) (palette/hex-of theme-name (get line-marks/color-keys kind)))
                (.fillRect context left rectangle-top width height))]
    (when change
      (fill! change box code-left top (- right code-left) level)
      (when-let [[span-start span-end] change-span]
        (when (< span-start span-end)
          (fill! change characters (+ code-left (* advance span-start)) top (* advance (- span-end span-start)) level))))
    (when gap-before
      (fill! gap-before seam code-left top (- right code-left) seam-height))
    (when gap-after
      (fill! gap-after seam code-left (- (+ top level) seam-height) (- right code-left) seam-height))
    (set! (.-globalAlpha context) 1)))

(defn tile-texture
  "`level` is canvas pixels per line."
  [editor-font {:keys [gutter-characters code-characters]} lines first-line end-line level code-colors theme-name]
  (let [font (code-font editor-font level "500")
        advance (measured-advance font)
        width (* advance (+ gutter-characters code-characters))
        height (* level (- end-line first-line))
        ^js tile-canvas (canvas width height)
        ^js context (.getContext tile-canvas "2d")
        number-right (* advance (- gutter-characters 1.5))
        code-left (* advance gutter-characters)
        styled-font (fn [{:keys [italic? bold?]}]
                      (str (when italic? "italic ") (code-font editor-font level (if bold? "700" "500"))))
        ;; The canvas may rewrite a font, so the last one set is kept here.
        current-font (volatile! font)
        use-font! (fn [wanted]
                    (when (not= wanted @current-font)
                      (vreset! current-font wanted)
                      (set! (.-font context) wanted)))]
    (set! (.-font context) font)
    (set! (.-textBaseline context) "middle")
    (doseq [line-index (range first-line end-line)]
      (let [{:keys [tokens number mark bracket-depth family] :as line} (get lines line-index)
            top (* level (- line-index first-line))
            y (+ top (* 0.5 level))]
        (draw-marks! context line theme-name {:code-left code-left :right width :top top :level level :advance advance})
        (when-let [gutter-text (if number (str number) mark)]
          (use-font! font)
          (set! (.-fillStyle context) (:color (code-colors/style code-colors theme-name :gutter)))
          (set! (.-textAlign context) "right")
          (.fillText context gutter-text number-right y))
        (set! (.-textAlign context) "left")
        (doseq [[kind shown column depth] (visible-runs tokens code-characters (or bracket-depth 0))]
          (when-not (= :space kind)
            (let [{:keys [color] :as token-style} (code-colors/style code-colors theme-name kind family)]
              (use-font! (styled-font token-style))
              (set! (.-fillStyle context) (or (when (= :bracket kind) (code-colors/bracket-color code-colors theme-name depth))
                                              color))
              (.fillText context shown (+ code-left (* advance column)) y))))))
    {:texture (texture-from-canvas tile-canvas)}))

(defn glow-texture
  "`runs` are maps of :column, :text, and glow settings. `margin` and
  `margin-lines` leave room for the glow."
  [editor-font level {:keys [columns margin margin-lines]} runs]
  (let [font (code-font editor-font level "500")
        advance (measured-advance font)
        ^js glow-canvas (canvas (* advance (+ columns (* 2 margin))) (* level (+ 1 (* 2 margin-lines))))
        ^js context (.getContext glow-canvas "2d")
        y (* level (+ 0.5 margin-lines))]
    (set! (.-textBaseline context) "middle")
    (set! (.-textAlign context) "left")
    (doseq [{:keys [column text color italic? bold? glow-color glow passes]} runs]
      (set! (.-font context) (str (when italic? "italic ") (code-font editor-font level (if bold? "700" "500"))))
      (set! (.-fillStyle context) color)
      (set! (.-shadowColor context) (or glow-color "transparent"))
      (set! (.-shadowBlur context) (* level (or glow 0)))
      (dotimes [_ (or passes 1)]
        (.fillText context text (* advance (+ margin column)) y)))
    {:texture (texture-from-canvas glow-canvas)}))

(defn title-texture
  "{:texture :aspect}. A dot marks unsaved changes."
  [editor-font {:keys [rank tag prefix dirty?] page-leaf :leaf} level theme-name]
  (let [leaf (if dirty? (str page-leaf " ●") page-leaf)
        prefix-font (code-font editor-font level "400")
        leaf-font (code-font editor-font level "700")
        rank-text (if rank (str "#" rank "  ") "")
        tag-text (if tag (str tag "  ") "")
        rank-width (text-width leaf-font rank-text)
        leaf-width (text-width leaf-font leaf)
        tag-width (text-width prefix-font tag-text)
        prefix-width (text-width prefix-font prefix)
        height (js/Math.round (* 1.4 level))
        middle (/ height 2)
        ^js title-canvas (canvas (+ rank-width tag-width prefix-width leaf-width 4) height)
        ^js context (.getContext title-canvas "2d")]
    (set! (.-textBaseline context) "middle")
    (set! (.-font context) leaf-font)
    (set! (.-fillStyle context) (palette/hex-of theme-name :ink-soft))
    (.fillText context rank-text 0 middle)
    (set! (.-font context) prefix-font)
    (.fillText context tag-text rank-width middle)
    (.fillText context prefix (+ rank-width tag-width) middle)
    (set! (.-font context) leaf-font)
    (set! (.-fillStyle context) (palette/hex-of theme-name :ink))
    (.fillText context leaf (+ rank-width tag-width prefix-width) middle)
    {:texture (texture-from-canvas title-canvas)
     :aspect (/ (.-width title-canvas) height)}))

(defn name-texture
  "{:texture :aspect}, for the names-only view."
  [editor-font label-parts theme-name]
  (let [level 72]
    (title-texture editor-font label-parts level theme-name)))

(defn tokenize-source [language-id text]
  (highlight/tokenize-capped language-id (source/split-lines text)))
