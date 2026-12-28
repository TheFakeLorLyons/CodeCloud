(ns codecloud.presentation.zoom
  "Zoom math: apparent size on screen, and when the editor and the cloud
  hand over to each other.")

(defn- half-angle-tangent [vertical-field-of-view-degrees]
  (Math/tan (/ (* vertical-field-of-view-degrees Math/PI) 360)))

(defn pixels-per-unit [distance vertical-field-of-view-degrees viewport-height]
  (if (<= distance 0)
    ##Inf
    (/ viewport-height (* 2 distance (half-angle-tangent vertical-field-of-view-degrees)))))

(defn distance-for-scale
  "Where one world unit covers `target-pixels`."
  [target-pixels vertical-field-of-view-degrees viewport-height]
  (/ viewport-height (* 2 target-pixels (half-angle-tangent vertical-field-of-view-degrees))))

(defn smoothstep [edge-start edge-end value]
  (let [fraction (max 0.0 (min 1.0 (double (/ (- value edge-start) (- edge-end edge-start)))))]
    (* fraction fraction (- 3 (* 2 fraction)))))

(def magnification-percents
  "For a grid cell. The least, the usual, the most, and one step."
  {:least 50 :usual 100 :most 300 :step 10})

(defn bounded-percent [percent]
  (let [{:keys [least usual most]} magnification-percents]
    (if (and (number? percent) (not (NaN? percent)))
      (max least (min most (Math/round (double percent))))
      usual)))

(def ^:private font-zoom-step
  "The share of the font size one VS Code zoom step takes."
  0.1)

(defn editor-zoom-steps
  "Font steps until the editor's text looks this far zoomed out. 150 is two
  thirds size, four steps."
  [threshold-percent]
  (let [;; VS Code stops font zoom out at half size, five steps down.
        deepest-zoom-out 5
        clamped (max 100 (min 200 threshold-percent))
        shrink (- 1 (/ 100 clamped))
        tolerance 0.000001]
    (min deepest-zoom-out
         (int (Math/ceil (- (/ shrink font-zoom-step) tolerance))))))

(defn text-scale-after-steps [steps]
  (- 1 (* font-zoom-step steps)))

(defn arrival-text-scale
  "The size of code where the cloud picks up from the editor."
  [threshold-percent]
  (/ 100 (max 100 (min 200 threshold-percent))))

(defn zoom-out-press
  "{:action :text-scale}, :action being :shrink or :open-cloud."
  [steps-taken threshold-percent]
  (let [steps-to-cloud (max 1 (editor-zoom-steps threshold-percent))]
    (if (< (inc steps-taken) steps-to-cloud)
      {:action :shrink :text-scale (text-scale-after-steps (inc steps-taken))}
      {:action :open-cloud :text-scale (arrival-text-scale threshold-percent)})))

(defn leak-dive [pressure elapsed-seconds]
  (let [leak-per-second 1.6]
    (max 0 (- pressure (* leak-per-second elapsed-seconds)))))

(defn press-dive
  "Pressure leaks, so only a deliberate push opens the editor."
  [pressure wheel-pixels elapsed-seconds]
  (let [pressure-per-notch 0.34
        notch-pixels 100
        largest-counted-notch 1.5
        notches (min largest-counted-notch (/ (Math/abs wheel-pixels) notch-pixels))]
    (min 1 (+ (leak-dive pressure elapsed-seconds) (* pressure-per-notch notches)))))

(defn framing-distance
  "Fits a sphere with a margin, by whichever of width or height is tighter."
  [radius vertical-field-of-view-degrees aspect-ratio]
  (let [half-vertical (/ (* vertical-field-of-view-degrees Math/PI) 360)
        half-horizontal (Math/atan (* (Math/tan half-vertical) aspect-ratio))
        margin 1.1]
    (/ (* radius margin) (Math/sin (min half-vertical half-horizontal)))))
