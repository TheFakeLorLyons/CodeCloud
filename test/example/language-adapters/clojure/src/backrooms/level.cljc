(ns backrooms.level
  "A level of the Backrooms: its theme, its exit, the almond water lying
  about, and where the smiler waits, drawn as text."
  (:require [backrooms.maze :as maze :refer [start]]
            [backrooms.rng :as rng]
            [clojure.string :as string]))

(def themes
  {0 {:number 0 :title "The Lobby" :wall \# :floor \. :sanity 10}
   1 {:number 1 :title "Habitable Zone" :wall \% :floor \, :sanity 8}
   2 {:number 2 :title "Pipe Dreams" :wall \= :floor \: :sanity 6}})

(def glyphs {:player \@ :smiler \S :exit \E :water \~})

(defn- place-water [random cells exit]
  (reduce (fn [water _]
            (loop []
              (let [cell (rng/below! random cells)]
                (if (or (water cell) (#{start exit} cell))
                  (recur)
                  (conj water cell)))))
          #{}
          (range (max 1 (quot cells 10)))))

(defn generate
  ([seed width height] (generate seed width height 0))
  ([seed width height number]
   {:pre [(contains? themes number)]}
   (let [random (rng/xorshift32 seed)
         the-maze (maze/carve width height random)
         from-start (maze/distances the-maze start)
         cells (maze/size the-maze)
         exit (reduce (fn [best cell] (if (> (from-start cell) (from-start best)) cell best))
                      start
                      (range cells))
         water (place-water random cells exit)
         threshold (quot (inc (apply max from-start)) 2)
         candidates (filterv #(and (>= (from-start %) threshold) (not= % exit) (not (water %)))
                             (range cells))]
     {:theme (themes number)
      :seed seed
      :maze the-maze
      :exit exit
      :water water
      :smiler (when (seq candidates) (rng/choice! random candidates))})))

(defn banner [{{:keys [number title]} :theme :keys [seed] {:keys [width height]} :maze}]
  (str "Level " number ": " title ", seed " seed ", " width " by " height))

(defn summary [{:keys [maze exit water smiler]}]
  (str "The exit is " ((maze/distances maze start) exit) " steps away. "
       "Almond water: " (count water) ". "
       "The smiler is " (if smiler "lurking" "absent") "."))

(defn- glyph [{:keys [exit theme]} {:keys [player smiler water]} cell]
  (cond
    (= cell player) (glyphs :player)
    (= cell smiler) (glyphs :smiler)
    (= cell exit) (glyphs :exit)
    (water cell) (glyphs :water)
    :else (:floor theme)))

(defn draw
  "The map as lines of text, with the player and smiler where `standing`
  puts them and the almond water it still holds."
  ([level] (draw level {:player start :smiler (:smiler level) :water (:water level)}))
  ([{:keys [maze theme] :as level} standing]
   (let [{:keys [width height]} maze
         blank (vec (repeat (inc (* 2 height)) (vec (repeat (inc (* 2 width)) (:wall theme)))))]
     (->> (range (maze/size maze))
          (reduce (fn [rows cell]
                    (let [[x y] (maze/position maze cell)
                          row (inc (* 2 y))
                          column (inc (* 2 x))]
                      (cond-> (assoc-in rows [row column] (glyph level standing cell))
                        (maze/open? maze cell :east) (assoc-in [row (inc column)] (:floor theme))
                        (maze/open? maze cell :south) (assoc-in [(inc row) column] (:floor theme)))))
                  blank)
          (mapv string/join)))))
