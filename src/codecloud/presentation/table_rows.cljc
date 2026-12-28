(ns codecloud.presentation.table-rows
  "Which rows of the minimaps' shared table are free, as {first-row
  length}, sorted.")

(defn taken
  "[first-row free], or nil when no stretch is long enough."
  [free wanted]
  (when-let [[start length] (first (filter (fn [[_start length]] (<= wanted length)) free))]
    [start (cond-> (dissoc free start)
             (> length wanted) (assoc (+ start wanted) (- length wanted)))]))

(defn given-back
  "Joins the free rows on either side."
  [free start length]
  (let [[before-start before-length] (first (rsubseq free < start))
        joins-before? (and before-start (= start (+ before-start before-length)))
        after-length (get free (+ start length) 0)]
    (assoc (dissoc free (+ start length))
           (if joins-before? before-start start)
           (+ (if joins-before? before-length 0) length after-length))))
