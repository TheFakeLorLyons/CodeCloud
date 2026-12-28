(ns codecloud.model.excerpt
  "The lines of a file that a tour names. A part is a definition's name, as
  a symbol, words the lines hold, or [from to], either end a line number or
  words. Lines count from one."
  (:require [clojure.string :as string]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.source :as source]))

(defn- lines-of-words [lines words]
  (let [height (count (source/split-lines words))]
    (when-not (string/blank? words)
      (for [start (range (- (count lines) (dec height)))
            :let [end (+ start height)]
            :when (string/includes? (string/join "\n" (subvec lines start end)) words)]
        [(inc start) end]))))

(defn- spans-of-definition
  "Within the file, which may have grown shorter than its definitions tell."
  [lines definitions definition-name]
  (let [line-count (count lines)]
    (for [{:keys [line end-line] found :name} definitions
          :when (and line (= definition-name found) (<= line line-count))]
      [line (min line-count (or end-line line))])))

(defn- span-between [lines [from to]]
  (let [line-count (count lines)
        start (if (string? from) (ffirst (lines-of-words lines from)) from)
        end (if (string? to)
              (some (fn [[_ last-line]] (when (and start (>= last-line start)) last-line)) (lines-of-words lines to))
              to)]
    (when (and start end (<= start end) (<= start line-count))
      [[start (min end line-count)]])))

(defn- spans-of [lines definitions part]
  (cond
    (symbol? part) (spans-of-definition lines definitions (name part))
    (string? part) (lines-of-words lines part)
    :else (span-between lines part)))

(defn joined
  "Spans in order. A gap of one line is shown, since a seam would take its
  row."
  [spans]
  (reduce (fn [kept [from to]]
            (let [[last-from last-to] (peek kept)]
              (if (and last-to (<= from (+ last-to 2)))
                (conj (pop kept) [last-from (max last-to to)])
                (conj kept [from to]))))
          []
          (sort spans)))

(defn definitions-of
  "Those of the file at `path`, among all of its page."
  [definitions path]
  (filter #(= path (:path % path)) definitions))

(defn find-parts
  "{:spans :missing}, :spans being [from to] in order and :missing the
  parts the file lacks. `lines` are a vector, and `definitions` the
  file's."
  [lines definitions parts]
  (let [found (map (juxt identity #(spans-of lines definitions %)) parts)]
    {:spans (joined (mapcat second found))
     :missing (into [] (comp (remove (comp seq second)) (map first)) found)}))

(defn moved
  "Where `spans` are once the lines `before` became those `after`. What was
  added at an end of one belongs to it."
  [spans before after]
  (let [kept (mapv (fn [[old new]] [(inc old) (inc new)]) (line-changes/shared-lines before after))
        line-after-last (inc (count after))]
    (joined (for [[from to] spans
                  :let [[_ line-above] (last (take-while (fn [[old]] (< old from)) kept))
                        [_ line-below] (first (drop-while (fn [[old]] (<= old to)) kept))
                        start (inc (or line-above 0))
                        end (dec (or line-below line-after-last))]
                  :when (<= start end)]
              [start end]))))

(defn first-lines
  "Of `spans`, at most `most-lines` lines from the top."
  [spans most-lines]
  (first (reduce (fn [[kept room] [from to]]
                   (if (pos? room)
                     [(conj kept [from (min to (+ from room -1))]) (- room (inc (- to from)))]
                     (reduced [kept room])))
                 [[] most-lines]
                 spans)))

(defn measures
  "As source/line-measures, of the lines in `spans`, wrapped to
  `wrap-width`."
  [lines spans wrap-width]
  (let [measured (map (fn [[from to]] (source/line-measures (subvec lines (dec from) to) wrap-width)) spans)]
    {:line-count (count lines)
     :longest-line (min wrap-width (reduce max 0 (map :longest-line measured)))
     :wrapped-lines (into {}
                          (mapcat (fn [[from] {:keys [wrapped-lines]}]
                                    (map (fn [[line wrapping]] [(+ line (dec from)) wrapping]) wrapped-lines))
                                  spans
                                  measured))}))
