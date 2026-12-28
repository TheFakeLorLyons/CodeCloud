(ns codecloud.presentation.sky-state
  "How dark the sky is, from 0 for day to 1 for night.")

(defn clock-night-amount
  "Day from 7 to 17 and night from 20 to 5."
  [hour]
  (let [dawn-start 5.0
        dawn-end 7.0
        dusk-start 17.0
        dusk-end 20.0
        ease (fn [fraction] (* fraction fraction (- 3 (* 2 fraction))))]
    (cond
      (< hour dawn-start) 1.0
      (< hour dawn-end) (- 1 (ease (/ (- hour dawn-start) (- dawn-end dawn-start))))
      (< hour dusk-start) 0.0
      (< hour dusk-end) (ease (/ (- hour dusk-start) (- dusk-end dusk-start)))
      :else 1.0)))

(defn night-amount
  "`light` is :day, :twilight, :night, or :clock. Anything else follows the
  editor theme."
  [light theme-kind local-hour]
  (let [twilight-night 0.5]
    (case light
      :day 0.0
      ;; Halfway, where the sunset is strongest.
      :twilight twilight-night
      :night 1.0
      :clock (clock-night-amount local-hour)
      (if (= :dark theme-kind) 1.0 0.0))))

(defn ink-amount
  "Pages and panels turn early in the dusk and never rest halfway, where
  neither look reads."
  [night]
  (let [turn-start 0.2
        turn-end 0.32
        fraction (max 0.0 (min 1.0 (/ (- night turn-start) (- turn-end turn-start))))]
    (* fraction fraction (- 3 (* 2 fraction)))))

(defn dusk-amount
  "Strongest halfway."
  [night]
  (- 1 (Math/abs (- (* 2 night) 1))))

(defn approach
  "Eases at the same pace at any frame rate."
  [current target elapsed-seconds]
  (let [seconds-to-close-most 1.2
        ;; Three time constants close 95 percent of the gap.
        time-constant (/ seconds-to-close-most 3)]
    (+ current (* (- target current) (- 1 (Math/exp (/ (- elapsed-seconds) time-constant)))))))
