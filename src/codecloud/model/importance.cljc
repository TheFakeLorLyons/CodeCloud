(ns codecloud.model.importance
  "How large a page's name is drawn, from 0 to 1.")

(def default-weights
  "A cloud file's :weights may name any other measurement too."
  {:functions 1.0
   :references 1.0
   :lines 1.0})

(defn- log-scaled
  "Keeps one huge file from flattening every other score."
  [value]
  (Math/log (inc value)))

(defn scores
  "{id importance}, the weighted mean of the scaled metrics, with the top at 1."
  [metrics-by-id weights]
  (let [weighted-metrics (keys weights)
        weight-of (fn [metric-key] (max 0 (get weights metric-key 0)))
        maxima (into {}
                     (map (fn [metric-key]
                            [metric-key (reduce max 0 (map #(log-scaled (get % metric-key 0))
                                                           (vals metrics-by-id)))]))
                     weighted-metrics)
        total-weight (reduce + (map weight-of weighted-metrics))
        raw-score (fn [metrics]
                    (if (pos? total-weight)
                      (/ (reduce + (map (fn [metric-key]
                                          (let [maximum (get maxima metric-key)]
                                            (if (pos? maximum)
                                              (* (weight-of metric-key)
                                                 (/ (log-scaled (get metrics metric-key 0)) maximum))
                                              0)))
                                        weighted-metrics))
                         total-weight)
                      0))
        raw-scores (update-vals metrics-by-id raw-score)
        top-score (reduce max 0 (vals raw-scores))]
    (update-vals raw-scores #(if (pos? top-score) (/ % top-score) 0))))
