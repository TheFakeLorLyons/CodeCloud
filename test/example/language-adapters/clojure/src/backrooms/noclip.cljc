(ns backrooms.noclip
  "Prints a level: clojure -M:noclip --seed 7 --width 8 --height 5 --level 0"
  (:require [backrooms.cli :as cli]
            [backrooms.level :as level]))

(defn -main [& arguments]
  (cli/run "noclip" arguments
           (fn [{:keys [seed width height] :as options}]
             (let [generated (level/generate seed width height (:level options))]
               (cli/print-lines (concat [(level/banner generated)]
                                        (level/draw generated)
                                        [(level/summary generated)]))))))
