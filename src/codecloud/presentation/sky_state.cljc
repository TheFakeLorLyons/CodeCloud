(ns codecloud.presentation.sky-state
  "How dark the sky is, from 0 for day to 1 for night."
  (:require [codecloud.presentation.easing :as easing]))

(defn clock-night-amount
  "Day from 7 to 17 and night from 20 to 5."
  [hour]
  (let [dawn-start 5.0
        dawn-end 7.0
        dusk-start 17.0
        dusk-end 20.0]
    (cond
      (< hour dawn-start) 1.0
      (< hour dawn-end) (- 1 (easing/smoothstep dawn-start dawn-end hour))
      (< hour dusk-start) 0.0
      (< hour dusk-end) (easing/smoothstep dusk-start dusk-end hour)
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
        turn-end 0.32]
    (easing/smoothstep turn-start turn-end night)))

(defn dusk-amount
  "Strongest halfway."
  [night]
  (- 1 (Math/abs (- (* 2 night) 1))))
