(ns backrooms.cli
  "What both commands take on the command line."
  (:require [backrooms.host :as host]
            [backrooms.notes :as notes]))

(def ^:private defaults {:seed 0 :width 8 :height 5 :level 0})

(def ^:private bounds
  "The whole numbers each numeric option takes, low and high inclusive."
  {"--seed" [0 0xFFFFFFFF] "--width" [1 1000] "--height" [1 1000] "--level" [0 2]})

(defn- usage-error [message]
  (ex-info message {:type ::usage}))

(defn- whole-number [flag text]
  (let [[low high] (bounds flag)
        number (some-> (re-matches #"[0-9]+" (str text)) parse-long)]
    (if (and number (<= low number high))
      number
      (throw (usage-error (str flag " takes a whole number from " low " to " high))))))

(defn parse-options
  "The options in `arguments`, where only escape takes --moves."
  [command arguments]
  (loop [options defaults
         [flag value & more] arguments]
    (case flag
      nil options
      ("-h" "--help") (assoc options :help? true)
      (cond
        (contains? bounds flag) (recur (assoc options (keyword (subs flag 2)) (whole-number flag value)) more)
        (not= ["escape" "--moves"] [command flag]) (throw (usage-error (str "unknown option " flag)))
        (nil? value) (throw (usage-error "--moves takes a value"))
        :else (recur (assoc options :moves value) more)))))

(defn print-lines [lines]
  (run! println lines))

(defn- print-help [command]
  (print-lines [(str "usage: " command " [--seed N] [--width W] [--height H] [--level 0|1|2]"
                     (when (= "escape" command) " [--moves wasdx]"))
                ""
                (notes/epilog)]))

(defn run
  "Parses `arguments` and hands the options to `command`, or prints help.
  A usage error ends the program with status 2."
  [command-name arguments command]
  (try
    (let [options (parse-options command-name arguments)]
      (if (:help? options)
        (print-help command-name)
        (command options)))
    (catch #?(:clj Exception :cljs :default) failure
      (if (= ::usage (:type (ex-data failure)))
        (host/exit! 2 (ex-message failure))
        (throw failure)))))
