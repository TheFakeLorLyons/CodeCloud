(ns backrooms.host
  "What reaching outside the program takes on the JVM."
  (:import (java.io BufferedReader)))

(defn read-input []
  (slurp ^BufferedReader *in*))

(defn exit! [status message]
  (binding [*out* *err*]
    (println message))
  (System/exit status))
