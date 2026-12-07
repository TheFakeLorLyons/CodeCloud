(ns backrooms.notes
  "Field notes left by earlier wanderers, shown under --help."
  {:clj-kondo/config '{:linters {:unresolved-symbol {:exclude [(backrooms.notes/defnote)]}}}}
  (:require [clojure.string :as string])
  #?(:cljs (:require-macros [backrooms.notes :refer [defnote]])))

(defonce ^:private shelf (atom (sorted-map)))

(def ^:dynamic *width* 72)

(defmacro defnote
  "Defines `note-name`, a note titled `title`, and shelves it for --help."
  [note-name title {:keys [level] :or {level 0}} & sentences]
  `(do (defn ~note-name [] (string/join " " [~@sentences]))
       (swap! shelf assoc ~title #(str "[level " ~level "] " ~title ": " (~note-name)))
       (var ~note-name)))

(defnote almond-water "almond water" {}
  "Drink it. It tastes of almonds, and the hum grows quieter for a while.")

(defnote smilers "smilers" {:level 1}
  "Teeth and eyes in the dark." "Walk away slowly; it moves on every second step.")

(defnote exits "exits" {:level 2}
  "Some say the exit hums at another pitch (a little higher)."
  ;; Brackets and semicolons in a string are text, never code: ( [ { ; } ] )
  "Some say there is no exit, only the walls repeating (defn), (ns), and (def).")

(defn- wrap [text]
  (->> (string/split text #"\s+")
       (reduce (fn [lines word]
                 (let [line (peek lines)]
                   (if (and line (> (+ (count line) 1 (count word)) *width*))
                     (conj lines word)
                     (conj (pop lines) (if line (str line " " word) word)))))
               [nil])
       (string/join \newline)))

(defn epilog []
  (string/join "\n\n" (map (comp wrap #(%)) (vals @shelf))))

(comment
  (binding [*width* 40] (println (epilog)))
  #_(defnote unused "unused" {} "a discarded form, which readers skip"))
