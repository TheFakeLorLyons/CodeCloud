(ns codecloud.counting
  "Counts, places, and times in words, the same on every platform."
  (:require [clojure.string :as string]))

(defn grouped-digits
  "With commas, as 12,840."
  [number]
  (let [number (or number 0)
        group-size 3]
    (if (neg? number)
      (str "-" (grouped-digits (- number)))
      (let [digits (str number)
            lead-size (let [leftover (rem (count digits) group-size)] (if (zero? leftover) group-size leftover))]
        (apply str (subs digits 0 lead-size)
               (map #(apply str "," %) (partition group-size (subs digits lead-size))))))))

(defn counted
  "As 1 page, or 3,204 pages."
  ([number noun] (counted number noun (str noun "s")))
  ([number noun plural]
   (str (grouped-digits number) " " (if (= 1 number) noun plural))))

(defn some-of
  "The first `most-listed`, and how many more there are."
  [items most-listed]
  (let [total (count items)]
    (str (string/join ", " (take most-listed items))
         (when (> total most-listed) (str ", and " (- total most-listed) " more")))))

(defn line-span [line end-line]
  (if (or (nil? end-line) (= line end-line))
    (str "line " line)
    (str "lines " line "-" end-line)))

(defn ago
  "Takes milliseconds. A unit takes over at one and a half of it, so 89
  minutes is in minutes and 90 is an hour."
  [now at]
  (let [seconds (quot (max 0 (- now at)) 1000)
        units [["minute" 60] ["hour" 3600] ["day" 86400] ["month" 2592000] ["year" 31536000]]
        [unit unit-seconds] (last (filter (fn [[_ unit-seconds]] (>= seconds (* 1.5 unit-seconds))) units))]
    (if unit
      (str (counted (quot seconds unit-seconds) unit) " ago")
      "a moment ago")))
