(ns codecloud.presentation.models
  "Models among the pages, such as a scene built in Blender. Each part, one
  thing of the scene, can say which code made it:

    {:name \"lamp\"
     :made-by [\"tower.py:14\" \"scene.py:10\"]       ; innermost line first
     :shaped-by [\"tower.py:7-15\" \"shapes.py:6-16\"]} ; functions that ran for it"
  (:require [clojure.string :as string]))

(defn place
  "{:path :line :end-line} of a note, or nil."
  [note]
  (when-let [[_ path line end-line] (re-matches #"(.+):(\d+)(?:-(\d+))?" (str note))]
    {:path path
     :line (parse-long line)
     :end-line (parse-long (or end-line line))}))

(defn uniquely-named
  "Parts that share a name are numbered."
  [parts]
  (second (reduce (fn [[counts named] {part-name :name :as part}]
                    (let [number (inc (get counts part-name 0))]
                      [(assoc counts part-name number)
                       (conj named (cond-> part (> number 1) (assoc :name (str part-name " (" number ")"))))]))
                  [{} []]
                  parts)))

(defn with-places
  "Parts with the :place that says most about each, if any. Its line made
  the fewest others, and so did its file, which tells it from a helper that
  makes many things."
  [parts]
  (let [counts (fn [part-of-note]
                 (frequencies (mapcat (fn [part] (distinct (map part-of-note (:made-by part)))) parts)))
        path-of (comp :path place)
        by-line (counts identity)
        by-file (counts path-of)]
    (mapv (fn [{:keys [made-by] :as part}]
            (assoc part :place (some-> (first (sort-by (juxt by-line (comp by-file path-of)) made-by)) place)))
          parts)))

(defn parts-of-line
  "Names of what the line made, or else of what the smallest function
  around it helped to make."
  [parts {:keys [path line]}]
  (let [note (str path ":" line)
        names-with (fn [holds?] (into #{} (comp (filter holds?) (map :name)) parts))
        made (names-with #(some #{note} (:made-by %)))]
    (if (seq made)
      made
      (let [around (->> (distinct (mapcat :shaped-by parts))
                        (filter #(string/starts-with? % (str path ":")))
                        (filter #(let [{start :line :keys [end-line]} (place %)] (<= start line end-line))))
            span (fn [function-note] (let [{start :line :keys [end-line]} (place function-note)] (- end-line start)))]
        (if (seq around)
          (let [innermost (apply min-key span around)]
            (names-with #(some #{innermost} (:shaped-by %))))
          #{})))))

;; Boxes are [[least-x least-y least-z] [most-x most-y most-z]]

(defn around
  "The box around several, or nil around none."
  [boxes]
  (when (seq boxes)
    [(apply mapv min (map first boxes)) (apply mapv max (map second boxes))]))

(defn- sizes [[least most]]
  (mapv - most least))

(defn ground-test
  "(fn [box]) for the ground everything else in `boxes` stands on, which is
  flat and far wider than the rest, such as a sea."
  [boxes]
  (let [flat-share 0.1
        wide-times 3
        widest (fn [box] (let [[width _ depth] (sizes box)] (max width depth)))
        flat? (fn [box] (<= (second (sizes box)) (* flat-share (widest box))))
        rest-box (around (remove flat? boxes))]
    (fn [box]
      (boolean (and rest-box (flat? box) (>= (widest box) (* wide-times (widest rest-box))))))))

(defn placed-box
  "Where `box`, in a model's meters, is in the cloud. A seat is as `seats`
  has it."
  [[x y z scale] box]
  (mapv (fn [corner] (mapv #(+ %1 (* scale %2)) [x y z] corner)) box))

(defn- fitting-scale
  "How many lines of code a meter is as tall as, for a model that doesn't
  say: `default-scale`, or more where the cloud would dwarf it. It grows in
  steps, so that a page that comes or goes leaves the model alone."
  [{:keys [box around?]} cloud]
  (let [default-scale 10
        [cloud-width cloud-height cloud-depth] (sizes cloud)
        [width height depth] (sizes box)
        wanted (if around?
                 (* 2 (max cloud-width cloud-depth))
                 (* 0.3 (min cloud-width cloud-height)))
        present (max 0.01 (if around? (max width depth) (max width height depth)))
        step 1.25
        steps (Math/floor (/ (Math/log (max 1 (/ wanted (* default-scale present)))) (Math/log step)))]
    (* default-scale (Math/pow step steps))))

(defn seats
  "Where each model's origin stands and how large a meter of it is, as
  {id [x y z scale]}, at the feet of the cloud. They share the middle in
  front of it, side by side, and one that goes :around the cloud has it in
  its own middle. `models` are {:id :box :around? :scale}, with boxes in
  meters around the origin."
  [models [[least-x least-y least-z] [most-x _ most-z] :as cloud]]
  (let [;; World units, or lines of code.
        gap 30
        ;; Room for the clouds around folders.
        drop-below 24
        middle (fn [least most] (* 0.5 (+ least most)))
        floor (- least-y drop-below)
        scaled (for [{:keys [box] :as model} models
                     :let [scale (or (:scale model) (fitting-scale model cloud))]]
                 (assoc model :scale scale :box (placed-box [0 0 0 scale] box)))
        in-front (remove :around? scaled)
        width (fn [{[[left] [right]] :box}] (- right left))
        whole-width (+ (transduce (map width) + 0 in-front) (* gap (dec (count in-front))))]
    (into (into {}
                (comp (filter :around?)
                      (map (fn [{:keys [id scale]}] [id [(middle least-x most-x) floor (middle least-z most-z) scale]])))
                scaled)
          (first (reduce (fn [[placed left] {:keys [id scale] [[box-left _ box-back]] :box :as model}]
                           [(assoc placed id [(- left box-left) floor (- (+ most-z gap) box-back) scale])
                            (+ left (width model) gap)])
                         [{} (- (middle least-x most-x) (* 0.5 whole-width))]
                         in-front)))))
