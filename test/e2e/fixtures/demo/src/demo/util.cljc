(ns demo.util)

(defn total
  "The sum of `amounts`."
  [amounts]
  (reduce + amounts))

(defn round-to [step value]
  (* step (Math/round (/ value step))))
