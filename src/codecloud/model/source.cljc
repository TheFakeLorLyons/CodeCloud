(ns codecloud.model.source
  "Text and path helpers. Paths use forward slashes."
  (:require [clojure.string :as string]))

(defn normalize-text
  "Drops the byte order mark and makes every line ending LF, so positions
  match the editor's."
  [text]
  (let [without-mark (if (string/starts-with? text "\uFEFF") (subs text 1) text)]
    (-> without-mark
        (string/replace "\r\n" "\n")
        (string/replace "\r" "\n"))))

(defn split-lines
  "A final newline starts no empty line, as editors count."
  [normalized-text]
  (if (= "" normalized-text)
    []
    (let [lines (string/split normalized-text #"\n" -1)]
      (if (= "" (peek lines)) (pop lines) lines))))

(defn clipped
  "With … in place of what is past the longest."
  [text longest]
  (if (> (count text) longest) (str (subs text 0 longest) "…") text))

(defn indentation [line]
  (count (re-find #"^[ \t]*" line)))

(defn shared-indentation
  "How far in all the lines begin, blank ones aside."
  [lines]
  (let [indentations (map indentation (remove string/blank? lines))]
    (if (seq indentations) (reduce min indentations) 0)))

(defn docstring-lines
  "Without the indentation the lines after the first share, as they are
  lined up under it."
  [[first-line & more]]
  (let [shared (shared-indentation more)]
    (cons (or first-line "") (map #(subs % (min shared (count %))) more))))

(defn words-and-marks
  "The names, numbers, and single marks of a text, without its spaces."
  [text]
  (re-seq #"[^\s(){}\[\]\"',;:.=<>&]+|\S" text))

;; Places in a text, counted from zero

(defn offset-of [text [line column]]
  (loop [lines-left line
         line-start 0]
    (if (zero? lines-left)
      (+ line-start column)
      (recur (dec lines-left) (inc (string/index-of text "\n" line-start))))))

(defn position-at
  "[line column] of an offset."
  [text offset]
  (loop [line 0
         line-start 0]
    (let [line-end (string/index-of text "\n" line-start)]
      (if (and line-end (< line-end offset))
        (recur (inc line) (inc line-end))
        [line (- offset line-start)]))))

(defn spliced
  "`edits` are [start end replacement] in offsets. None overlap, and those
  at one place go in as they are listed."
  [text edits]
  (reduce (fn [current [start end replacement]] (str (subs current 0 start) replacement (subs current end)))
          text
          (reverse (sort-by first edits))))

(defn character-at
  "nil outside the text."
  [text index]
  (when (< -1 index (count text))
    (subs text index (inc index))))

(defn character-code [text index]
  #?(:clj (int (.charAt ^String text (int index)))
     :cljs (.charCodeAt text index)))

;; Lines as a page shows them

(def tab-size 4)

(def wrap-width
  "Columns of code in a page's row. Longer lines wrap."
  100)

(defn expand-tabs [text start]
  (if (string/includes? text "\t")
    (loop [index 0
           column start
           expanded (transient [])]
      (if (< index (count text))
        (let [character (subs text index (inc index))]
          (if (= "\t" character)
            (let [stop (* tab-size (inc (quot column tab-size)))]
              (recur (inc index) stop (reduce conj! expanded (repeat (- stop column) " "))))
            (recur (inc index) (inc column) (conj! expanded character))))
        (apply str (persistent! expanded))))
    text))

(defn wrapping
  "{:breaks :indent} of a line with its tabs expanded, or nil when it fits.
  :breaks are the columns where further rows start. Rows end after a space
  where one fits."
  [shown width]
  (when (> (count shown) width)
    (let [length (count shown)
          space? (fn [index] (= \space (nth shown index)))
          indent (min (count (re-find #"^ *" shown)) (quot width 2))]
      (loop [start 0
             room width
             breaks []]
        (if (<= (- length start) room)
          {:breaks breaks :indent indent}
          (let [limit (+ start room)
                content-start (loop [index start]
                                (if (and (< index limit) (space? index)) (recur (inc index)) index))
                word-start (loop [index limit]
                             (cond
                               (<= index content-start) nil
                               (and (space? (dec index)) (not (space? index))) index
                               :else (recur (dec index))))
                row-end (or word-start limit)]
            (recur row-end (- width indent) (conj breaks row-end))))))))

(defn line-measures
  "{:line-count :longest-line :wrapped-lines}, in columns. :wrapped-lines
  maps one-based line numbers to their `wrapping`."
  ([lines] (line-measures lines wrap-width))
  ([lines width]
   (let [shown-lines (map #(expand-tabs % 0) lines)
         wrapped (into {}
                       (keep-indexed (fn [index shown]
                                       (when-let [wrapped-line (wrapping shown width)]
                                         [(inc index) wrapped-line])))
                       shown-lines)]
     (cond-> {:line-count (count lines)
              :longest-line (reduce max 0 (map count shown-lines))}
       (seq wrapped) (assoc :wrapped-lines wrapped)))))

(defn forward-slashes [path]
  (string/replace path "\\" "/"))

(defn directory-of [path]
  (let [slash-index (string/last-index-of path "/")]
    (if (and slash-index (pos? slash-index)) (subs path 0 slash-index) "")))

(defn inside?
  "Whether the path is `directory` or in it, \"\" being the topmost."
  [path directory]
  (or (= "" directory) (= path directory) (string/starts-with? path (str directory "/"))))

(defn file-name [path]
  (subs path (inc (or (string/last-index-of path "/") -1))))

(defn file-extension [path]
  (let [name-part (file-name path)
        dot-index (string/last-index-of name-part ".")]
    (when (and dot-index (pos? dot-index))
      (string/lower-case (subs name-part (inc dot-index))))))

(defn without-extension [path]
  (string/replace path #"\.[^./]+$" ""))

(defn shared-folders
  "How many folders two paths share, more for files nearer to each other."
  [path other-path]
  (count (take-while true? (map = (string/split path #"/") (string/split other-path #"/")))))

(defn joined
  "nil when it climbs above the root."
  [directory relative]
  (loop [remaining (concat (when-not (string/blank? directory) (string/split directory #"/"))
                           (string/split relative #"/"))
         result []]
    (if-let [part (first remaining)]
      (case part
        ("" ".") (recur (rest remaining) result)
        ".." (when (seq result) (recur (rest remaining) (pop result)))
        (recur (rest remaining) (conj result part)))
      (string/join "/" result))))

(defn ancestor-directories
  "Nearest first, \"\" last."
  [path]
  (loop [directory (directory-of path)
         found []]
    (if (string/blank? directory)
      (conj found "")
      (recur (directory-of directory) (conj found directory)))))

(defn first-present [paths candidates]
  (some #(when (and % (contains? paths %)) %) candidates))
