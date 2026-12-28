(ns codecloud.presentation.easing
  "How a value gets from one amount to another.")

(defn smoothstep [edge-start edge-end value]
  (let [fraction (max 0.0 (min 1.0 (double (/ (- value edge-start) (- edge-end edge-start)))))]
    (* fraction fraction (- 3 (* 2 fraction)))))

(defn approach
  "A frame's step toward `target`, at the same pace at any frame rate. It
  lands once too close to see, since what follows the value is drawn again
  as long as that changes."
  [current target rate elapsed-seconds]
  (let [unseen-gap 1e-4
        next-value (+ current (* (- target current) (- 1 (Math/exp (- (* rate elapsed-seconds))))))]
    (if (< (abs (- target next-value)) unseen-gap)
      target
      next-value)))
