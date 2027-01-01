(ns codecloud.presentation.terminal
  "Terminal output as plain lines for a log."
  (:require [clojure.string :as string]))

(def empty-state {:escape "" :line ""})

(def ^:private escape-sequence
  #"\u001b(?:\[[0-?]*[ -/]*[@-~]|[\]PX^_][^\u0007\u001b]*(?:\u0007|\u001b\\)|[()*+][0-9A-Za-z]|[0-OQ-WYZ\\`a-~])")

(def ^:private redraw-sequence
  "Sent by programs that draw over the terminal in place."
  #"\u001b\[(?:\?1049h|\?47h|\d*[AF])")

(def ^:private column-mark
  "Stands for a cursor move until the line's length is known."
  \uE000)

(defn- spacing
  "Programs that place words by column write no spaces between them."
  [escape-text]
  (if-let [[_ amount final] (re-matches #"\u001b\[(\d*)([CG])" escape-text)]
    (let [amount (max 1 (or (parse-long amount) 1))]
      (if (= "C" final)
        (apply str (repeat amount " "))
        (str column-mark amount column-mark)))
    ""))

(def ^:private unfinished-escape
  "At the end of a chunk."
  #"\u001b(?:\[[0-?]*[ -/]*|[\]PX^_][^\u0007\u001b]*\u001b?|[()*+])?")

(defn- split-escape [text]
  (let [longest-pending 4096
        cleaned (string/replace text escape-sequence spacing)
        last-escape (string/last-index-of cleaned "\u001b")
        ;; The terminator of an unfinished string may itself be cut in half.
        start (some (fn [index] (when (and index (re-matches unfinished-escape (subs cleaned index))) index))
                    [(when (pos? (or last-escape 0)) (string/last-index-of cleaned "\u001b" (dec last-escape)))
                     last-escape])
        pending (when start (subs cleaned start))
        kept (if start (subs cleaned 0 start) cleaned)]
    (if (and pending (<= (count pending) longest-pending))
      [kept pending]
      ;; A sequence this long never ends. Dropping it bounds the memory.
      [kept ""])))

(defn- printable-character? [character]
  (let [code #?(:clj (int character) :cljs (.charCodeAt character 0))]
    (or (= 9 code) (and (>= code 32) (not= 127 code)))))

(defn feed
  "{:state :lines :redraws?}. :redraws? when it drew over earlier lines,
  which a log can't show."
  [{:keys [escape line]} output]
  (let [input (str escape output)
        redraws? (boolean (re-find redraw-sequence input))
        [text pending-escape] (split-escape input)
        characters (vec text)
        ;; A return that ends the chunk may be half of a line end.
        returns-held (count (take-while #(= \return %) (rseq characters)))
        character-count (- (count characters) returns-held)]
    (loop [index 0
           current line
           completed []]
      (if (>= index character-count)
        {:state {:escape (str (apply str (repeat returns-held \return)) pending-escape) :line current}
         :lines (apply str completed)
         :redraws? redraws?}
        (let [character (nth characters index)
              following (when (< (inc index) character-count) (nth characters (inc index)))]
          (cond
            (= column-mark character)
            (let [mark-end (or (first (filter #(= column-mark (nth characters %)) (range (inc index) character-count)))
                               character-count)
                  column (dec (or (parse-long (apply str (subvec characters (inc index) mark-end))) 1))]
              (recur (inc mark-end)
                     (str current (apply str (repeat (- column (count current)) " ")))
                     completed))

            (= \newline character) (recur (inc index) "" (conj completed current "\n"))
            (and (= \return character) (contains? #{\return \newline} following)) (recur (inc index) current completed)
            (= \return character) (recur (inc index) "" completed)
            (= \backspace character) (recur (inc index) (subs current 0 (max 0 (dec (count current)))) completed)
            (printable-character? character) (recur (inc index) (str current character) completed)
            :else (recur (inc index) current completed)))))))

(defn flush-line
  "The line without a newline, such as a prompt. One that a return ended
  waits, since what comes next ends or replaces it."
  [{:keys [escape line] :as state}]
  (if (string/starts-with? escape "\r")
    {:state state :lines ""}
    {:state (assoc state :line "") :lines line}))
