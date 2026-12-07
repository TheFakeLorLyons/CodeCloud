(ns codecloud.model.source
  "Text and path helpers shared by the parsers, the host, and the view.
  Paths use forward slashes."
  (:require [clojure.string :as string]))

(defn normalize-text
  "`text` without a leading byte order mark and with every line ending as
  LF, so line and column numbers agree with the editor's."
  [text]
  (let [without-mark (if (string/starts-with? text "\uFEFF") (subs text 1) text)]
    (-> without-mark
        (string/replace "\r\n" "\n")
        (string/replace "\r" "\n"))))

(defn split-lines
  "Lines of normalized text, counted as editors count them, where a final
  newline ends the last line and starts no empty one."
  [normalized-text]
  (if (= "" normalized-text)
    []
    (let [lines (string/split normalized-text #"\n" -1)]
      (if (= "" (peek lines)) (pop lines) lines))))

(defn line-count [normalized-text]
  (count (split-lines normalized-text)))

;; Lines as a page shows them

(def tab-size
  "Columns between tab stops in code, the editor's usual width."
  4)

(def wrap-width
  "Columns of code a page's row holds. A longer line wraps onto the rows
  below it, so no text hides."
  100)

(defn expand-tabs
  "`text` starting at column `start` with each tab turned into the spaces
  that reach its stop, so text draws where columns count it."
  [text start]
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
  "How the line `shown`, its tabs expanded, wraps at `width` columns, or
  nil when it fits: {:breaks :indent}, the column where each row after the
  first starts and the spaces those rows begin with, the line's own
  indent up to half the width. A row ends after the last space that lets
  it fit, or at the width when one word fills it."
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
  "{:line-count :longest-line :wrapped-lines} of a file's `lines`: the
  longest line in columns, tabs reaching their stops, and for each line
  wider than wrap-width, by its one-based number, how it wraps. A file whose
  lines all fit has no :wrapped-lines."
  [lines]
  (let [shown-lines (map #(expand-tabs % 0) lines)
        wrapped (into {}
                      (keep-indexed (fn [index shown]
                                      (when-let [wrapped-line (wrapping shown wrap-width)]
                                        [(inc index) wrapped-line])))
                      shown-lines)]
    (cond-> {:line-count (count lines)
             :longest-line (reduce max 0 (map count shown-lines))}
      (seq wrapped) (assoc :wrapped-lines wrapped))))

(defn directory-of [path]
  (let [slash-index (string/last-index-of path "/")]
    (if (and slash-index (pos? slash-index)) (subs path 0 slash-index) "")))

(defn file-name [path]
  (subs path (inc (or (string/last-index-of path "/") -1))))

(defn file-extension
  "Lower-case extension of a path, without its dot, or nil."
  [path]
  (let [name-part (file-name path)
        dot-index (string/last-index-of name-part ".")]
    (when (and dot-index (pos? dot-index))
      (string/lower-case (subs name-part (inc dot-index))))))
