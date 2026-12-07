(ns backrooms.smiler
  "The smiler, which closes in one cell at a time along the shortest way."
  (:require [backrooms.maze :as maze]))

(defn stalk [the-maze smiler prey]
  (let [distance (maze/distances the-maze prey)]
    (if (zero? (distance smiler))
      smiler
      (or (some #(when (= (distance %) (dec (distance smiler))) %)
                (maze/exits the-maze smiler))
          smiler))))
