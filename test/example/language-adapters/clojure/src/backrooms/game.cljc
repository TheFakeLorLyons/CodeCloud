(ns backrooms.game
  "Escape: walking a level to its exit before the hum or the smiler catches
  up. Each move is a letter, w a s d to walk and x to wait."
  (:require [backrooms.level :as level]
            [backrooms.maze :as maze]
            [backrooms.smiler :refer [stalk]]
            [clojure.string :as string]))

(def ^:private sides-by-letter {\w :north \a :west \s :south \d :east})

(def ^:private water-restores 4)

(defn begin [level]
  {:level level
   :player maze/start
   :turn 0
   :sanity (get-in level [:theme :sanity])
   :water (:water level)
   :smiler (:smiler level)})

(defmulti act
  "The escape after the move a turn makes, with the verb that tells it."
  (fn [_escape move] (if (= move \x) :wait :walk)))

(defmethod act :wait [escape _move]
  (assoc escape :verb "waits at"))

(defmethod act :walk [{:keys [player] {the-maze :maze} :level :as escape} move]
  (if-let [target (maze/through the-maze player (sides-by-letter move))]
    (assoc escape :player target :verb "to")
    (assoc escape :verb "stays at")))

(defn- drink [{:keys [player water] :as escape}]
  (if (water player)
    (-> escape
        (update :water disj player)
        (update :sanity #(min (get-in escape [:level :theme :sanity]) (+ % water-restores)))
        (update :notes conj "drank almond water"))
    escape))

(defn- creep [{:keys [smiler player turn] {the-maze :maze} :level :as escape}]
  (if smiler
    (let [moved (if (even? turn) (stalk the-maze smiler player) smiler)]
      (-> escape
          (assoc :smiler moved)
          (update :notes conj (str "smiler " ((maze/distances the-maze player) moved) " away"))))
    escape))

(defn ending [{:keys [player smiler sanity turn] {:keys [exit theme]} :level}]
  (cond
    (= player exit) (str "You noclip through the exit into Level " (inc (:number theme)) " after " turn " turns.")
    (= smiler player) (str "The smiler grins. Caught on turn " turn ".")
    (<= sanity 0) (str "The hum drowns out your thoughts. Lost on turn " turn ".")))

(defn- turn-line [{:keys [turn verb player sanity notes] {the-maze :maze} :level} move]
  (let [[x y] (maze/position the-maze player)]
    (string/join "; " (into [(str "turn " turn ": " move " " verb " " x "," y) (str "sanity " sanity)] notes))))

(defn take-turn [escape move]
  (-> escape
      (update :turn inc)
      (assoc :notes [])
      (act move)
      drink
      (update :sanity dec)
      creep))

(defn play
  "[escape lines]: the escape after `moves`, and one line for every turn
  taken, then how it ended."
  [escape moves]
  (let [{:keys [ended? lines] after-moves :escape}
        (reduce (fn [{current :escape written :lines} move]
                  (let [after (take-turn current move)
                        with-turn (conj written (turn-line after move))]
                    (if-let [end (ending after)]
                      (reduced {:escape after :lines (conj with-turn end) :ended? true})
                      {:escape after :lines with-turn})))
                {:escape escape :lines []}
                (filter (set "wasdx") moves))]
    [after-moves
     (cond-> lines
       (not ended?) (conj (str "Still wandering after " (:turn after-moves) " turns.")))]))

(defn draw [{:keys [level player smiler water]}]
  (level/draw level {:player player :smiler smiler :water water}))
