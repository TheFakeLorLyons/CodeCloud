(ns backrooms.escape
  "Plays a level: clojure -M:escape --seed 7 --moves ddssa"
  (:require [backrooms.cli :as cli]
            [backrooms.game :as game]
            [backrooms.host :as host]
            [backrooms.level :as level]))

(defn -main [& arguments]
  (cli/run "escape" arguments
           (fn [{:keys [seed width height moves] :as options}]
             (let [escape (game/begin (level/generate seed width height (:level options)))
                   _ (cli/print-lines (cons (level/banner (:level escape)) (game/draw escape)))
                   [after lines] (game/play escape (or moves (host/read-input)))]
               (cli/print-lines (concat lines (game/draw after)))))))
