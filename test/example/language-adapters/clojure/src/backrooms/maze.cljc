(ns backrooms.maze
  "Level 0's corridors: a grid of cells carved into a maze by a walk that
  backs up at dead ends, then opened into rooms."
  (:require [backrooms.rng :as rng :refer [below!]]))

(def start 0)

(def sides {:north 1 :east 2 :south 4 :west 8})

;; Every walk, draw, and search goes north, east, south, west, in that order.
(def steps
  [{:side :north :dx 0 :dy -1 :opposite :south}
   {:side :east :dx 1 :dy 0 :opposite :west}
   {:side :south :dx 0 :dy 1 :opposite :north}
   {:side :west :dx -1 :dy 0 :opposite :east}])

(defrecord Maze [width height passages])

(defn empty-maze [width height]
  (->Maze width height (vec (repeat (* width height) 0))))

(defn size [{:keys [width height]}]
  (* width height))

(defn position [{:keys [width]} cell]
  [(mod cell width) (quot cell width)])

(defn neighbor [{:keys [width height] :as maze} cell {:keys [dx dy]}]
  (let [[x y] (position maze cell)
        [nx ny] [(+ x dx) (+ y dy)]]
    (when (and (< -1 nx width) (< -1 ny height))
      (+ (* ny width) nx))))

(defn neighbors [maze cell]
  (for [step steps
        :let [other (neighbor maze cell step)]
        :when other]
    [step other]))

(defn open? [maze cell side]
  (pos? (bit-and (get-in maze [:passages cell]) (sides side))))

(defn open [maze cell {:keys [side opposite] :as step}]
  (let [other (or (neighbor maze cell step)
                  (throw (ex-info "no cell beyond this one" {:cell cell :side side})))]
    (-> maze
        (update-in [:passages cell] bit-or (sides side))
        (update-in [:passages other] bit-or (sides opposite)))))

(defn through
  "The cell beyond `side` of `cell` when a passage leads there."
  [maze cell side]
  (when (open? maze cell side)
    (neighbor maze cell (some #(when (= side (:side %)) %) steps))))

(defn exits [maze cell]
  (into [] (comp (filter (fn [[{:keys [side]}]] (open? maze cell side)))
                 (map second))
        (neighbors maze cell)))

(defn distances [maze origin]
  (loop [found (assoc (vec (repeat (size maze) -1)) origin 0)
         queue [origin]
         head 0]
    (if (= head (count queue))
      found
      (let [cell (queue head)
            fresh (filterv #(neg? (found %)) (exits maze cell))]
        (recur (reduce #(assoc %1 %2 (inc (found cell))) found fresh)
               (into queue fresh)
               (inc head))))))

(defn- carve-corridors [maze random]
  (loop [maze maze
         visited #{start}
         trail [start]]
    (if-let [current (peek trail)]
      (let [options (vec (remove (comp visited second) (neighbors maze current)))]
        (if (empty? options)
          (recur maze visited (pop trail))
          (let [[step other] (rng/choice! random options)]
            (recur (open maze current step) (conj visited other) (conj trail other)))))
      maze)))

(defn- open-rooms [maze random]
  (reduce (fn [maze _]
            (let [cell (below! random (size maze))
                  step (steps (below! random 4))]
              (cond-> maze
                (neighbor maze cell step) (open cell step))))
          maze
          (range (max 1 (quot (size maze) 6)))))

(defn carve [width height random]
  (-> (empty-maze width height)
      (carve-corridors random)
      (open-rooms random)))
