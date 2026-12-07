(ns backrooms.host
  "What reaching outside the program takes in Node, under nbb."
  (:require ["fs" :as fs]))

(defn read-input []
  (.readFileSync fs 0 "utf8"))

(defn exit! [status message]
  (.error js/console message)
  (js/process.exit status))
