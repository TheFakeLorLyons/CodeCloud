(ns demo.core
  (:require [demo.util :as util]))

(defn area
  "The floor area of a room `width` by `depth`."
  [width depth]
  (* width depth))

(def rooms
  {:kitchen [4 5]
   :study [3 3]
   :hall [2 6]})

(defn floor-area []
  (util/total (map (fn [[width depth]] (area width depth)) (vals rooms))))

(comment
  (floor-area))
