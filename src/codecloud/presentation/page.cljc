(ns codecloud.presentation.page
  "A page's shape, origin at its center, y up, one unit per row of code.
  Long lines wrap onto more rows and long files into columns. Panel lines
  count lines, file headings included. Rows count what is drawn."
  (:require [codecloud.collections :as collections]
            [codecloud.model.source :as source]))

(def padding
  "Between the page's edge and its contents."
  1.4)

(def header-height
  "The band that names the page."
  2.4)

(def column-gap 3.0)

(def tab-size source/tab-size)

;; A file with :parts, [from to] spans of its lines in order, shows only
;; those, with a row for the seam between two. When old and new lines stand
;; among each other, its parts and wraps count all of them, and :line-rows
;; tells where each line of one version stands, counting from one.

(defn- shown-line-count
  "One for an empty file, for the caret."
  [{:keys [line-count parts]}]
  (if parts
    (reduce (fn [total [from to]] (+ total 2 (- to from))) -1 parts)
    (max 1 (or line-count 0))))

(defn- line-offset
  "How far down its file's rows a line stands. nil for one left out."
  [{:keys [parts]} line]
  (if parts
    (loop [remaining parts
           offset 0]
      (when-let [[from to] (first remaining)]
        (if (<= line to)
          (when (>= line from) (+ offset (- line from)))
          (recur (rest remaining) (+ offset 2 (- to from))))))
    (dec line)))

(defn- offset-line
  "[line seam?], a seam giving the line under it."
  [{:keys [parts]} offset]
  (if parts
    (loop [[[from to] & more] parts
           rows-left offset]
      (let [length (inc (- to from))]
        (cond
          (or (< rows-left length) (empty? more)) [(min to (+ from rows-left)) false]
          (= rows-left length) [(ffirst more) true]
          :else (recur more (- rows-left length 1)))))
    [(inc offset) false]))

(defn- row-of-line [{:keys [line-rows]} line]
  (if line-rows (get line-rows (dec line)) line))

(defn- line-on-row
  "[line own?], the line after it when the row has none of this version's."
  [{:keys [line-rows]} row]
  (if line-rows
    (let [index (count (take-while #(< % row) line-rows))]
      [(min (inc index) (count line-rows)) (= row (get line-rows index))])
    [row true]))

(defn rows-of-parts
  "Of `rows`, one for each line of a file, those `parts` show, with
  `seam-row` between two."
  [rows parts seam-row]
  (into [] (comp (map (fn [[from to]] (subvec rows (dec from) to))) (interpose [seam-row]) cat) parts))

(defn panel-lines
  "With a heading before each file when there are several."
  [files]
  (+ (reduce + 0 (map shown-line-count files))
     (if (> (count files) 1) (count files) 0)))

(defn- column-count
  "Keeps the page no more than about one and a half times taller than wide."
  [row-count column-width]
  (let [tallest-ratio 1.6]
    (max 1 (Math/round (Math/sqrt (/ row-count (* tallest-ratio column-width)))))))

(defn- panel-wraps [files]
  (let [headings? (> (count files) 1)]
    (loop [remaining files
           first-panel-line 0
           wraps (sorted-map)]
      (if-let [file (first remaining)]
        (let [start (+ first-panel-line (if headings? 1 0))]
          (recur (rest remaining)
                 (+ start (shown-line-count file))
                 (reduce-kv (fn [result line wrapping] (assoc result (+ start (line-offset file line)) wrapping))
                            wraps
                            (:wrapped-lines file))))
        wraps))))

(defn- places-of-wraps
  "[{:line :first-row :extra}], :extra being the rows past the first."
  [wraps]
  (loop [remaining (seq wraps)
         rows-added 0
         placed []]
    (if-let [[line {:keys [breaks]}] (first remaining)]
      (recur (rest remaining)
             (+ rows-added (count breaks))
             (conj placed {:line line :first-row (+ line rows-added) :extra (count breaks)}))
      placed)))

(defn- code-widths
  "{:code-characters :gutter-characters}. Short files still read as pages,
  and longer lines wrap."
  [longest-line largest-line-number]
  (let [shortest-column 24]
    {:code-characters (max shortest-column (min source/wrap-width longest-line))
     :gutter-characters (+ 2 (max 3 (count (str largest-line-number))))}))

(defn- column-width-of [{:keys [code-characters gutter-characters]} character-width]
  (* character-width (+ gutter-characters code-characters)))

(defn- with-size [{:keys [columns rows column-width] :as page-geometry}]
  (let [width (+ (* 2 padding) (* columns column-width) (* (dec columns) column-gap))
        height (+ (* 2 padding) header-height rows)]
    (assoc page-geometry
           :width width
           :height height
           :radius (* 0.5 (Math/sqrt (+ (* width width) (* height height)))))))

(defn geometry
  "A page being edited passes `fixed-columns`, so its rows never jump
  between columns."
  ([files character-width] (geometry files character-width nil))
  ([files character-width fixed-columns]
   (let [line-count (max 1 (panel-lines files))
         wraps (panel-wraps files)
         placed-wraps (places-of-wraps wraps)
         row-count (+ line-count (reduce + 0 (map :extra placed-wraps)))
         {:keys [code-characters gutter-characters] :as widths}
         (code-widths (reduce max 0 (map #(:longest-line % 80) files))
                      (reduce max 1 (map #(:line-count % 0) files)))
         column-width (column-width-of widths character-width)
         columns (or fixed-columns (column-count row-count column-width))]
     (with-size
       {:line-count line-count
        :row-count row-count
        ;; What text and minimaps are drawn for, quick to compare each frame.
        :shape-key (hash [row-count columns code-characters gutter-characters character-width wraps])
        :wraps wraps
        :wrapped-rows placed-wraps
        :columns columns
        :rows (int (Math/ceil (/ row-count columns)))
        :code-characters code-characters
        :gutter-characters gutter-characters
        :character-width character-width
        :column-width column-width}))))

(defn dealt-geometry
  "For rows already cut to wrap and dealt into `columns` of `rows`."
  [{:keys [columns rows longest-line largest-line-number character-width]}]
  (let [{:keys [code-characters gutter-characters] :as widths} (code-widths longest-line largest-line-number)
        row-count (* columns rows)]
    (with-size
      (assoc widths
             :line-count row-count
             :row-count row-count
             :shape-key (hash [row-count columns code-characters gutter-characters character-width])
             :columns columns
             :rows rows
             :character-width character-width
             :column-width (column-width-of widths character-width)))))

(defn- last-placed [placed wanted?]
  (loop [low 0
         high (dec (count placed))
         found nil]
    (if (> low high)
      found
      (let [middle (quot (+ low high) 2)
            entry (nth placed middle)]
        (if (wanted? entry)
          (recur (inc middle) high entry)
          (recur low (dec middle) found))))))

(defn first-row
  "Zero-based."
  [{:keys [wrapped-rows]} panel-line]
  (if-let [{:keys [line extra] wrapped-first :first-row} (last-placed wrapped-rows #(< (:line %) panel-line))]
    (+ panel-line (- wrapped-first line) extra)
    panel-line))

(defn row-place
  "[panel-line segment], 0 being the line's first row."
  [{:keys [wrapped-rows]} row]
  (if-let [{:keys [line extra] wrapped-first :first-row} (last-placed wrapped-rows #(<= (:first-row %) row))]
    (if (<= row (+ wrapped-first extra))
      [line (- row wrapped-first)]
      [(- row (- wrapped-first line) extra) 0])
    [row 0]))

(defn- last-row [page-geometry panel-line]
  (+ (first-row page-geometry panel-line)
     (count (get-in page-geometry [:wraps panel-line :breaks]))))

(defn code-top [{:keys [height]}]
  (- (/ height 2) padding header-height))

(defn column-left
  "Where its line numbers start."
  [{:keys [width column-width]} column]
  (+ (- (/ width 2)) padding (* column (+ column-width column-gap))))

(defn row-center
  "[x y] at the start of the row's code."
  [{:keys [rows gutter-characters character-width] :as page-geometry} row]
  (let [column (quot row rows)
        in-column (mod row rows)]
    [(+ (column-left page-geometry column) (* gutter-characters character-width))
     (- (code-top page-geometry) in-column 0.5)]))

(defn line-center
  "[x y] at the start of the line's code."
  [page-geometry panel-line]
  (row-center page-geometry (first-row page-geometry panel-line)))

(defn- segment-start [page-geometry panel-line segment]
  (let [{:keys [breaks indent]} (get-in page-geometry [:wraps panel-line])]
    (if (zero? segment) [0 0] [(nth breaks (dec segment)) indent])))

(defn column-point
  "[x y]. A column where the line wraps starts the next row."
  [{:keys [character-width] :as page-geometry} panel-line column]
  (let [segment (count (take-while #(<= % column) (get-in page-geometry [:wraps panel-line :breaks])))
        [start indent] (segment-start page-geometry panel-line segment)
        [x y] (row-center page-geometry (+ (first-row page-geometry panel-line) segment))]
    [(+ x (* character-width (+ indent (- column start)))) y]))

(defn row-pieces
  "[{:row :from :to :offset}], :offset being the row's column where the
  piece starts."
  [page-geometry panel-line from to]
  (let [starts (into [0] (get-in page-geometry [:wraps panel-line :breaks]))
        line-first-row (first-row page-geometry panel-line)]
    (for [[segment start] (map-indexed vector starts)
          :let [end (get starts (inc segment))
                piece-from (max from start)
                piece-to (if end (min to end) to)]
          :when (< piece-from piece-to)
          :let [[_ indent] (segment-start page-geometry panel-line segment)]]
      {:row (+ line-first-row segment)
       :from piece-from
       :to piece-to
       :offset (+ indent (- piece-from start))})))

(defn column-spans
  "[[[x y] width]], one per row the span is on."
  [{:keys [code-characters character-width] :as page-geometry} panel-line from to]
  (if (>= from to)
    [[(column-point page-geometry panel-line from) 0]]
    (for [{:keys [row offset] piece-from :from piece-to :to} (row-pieces page-geometry panel-line from to)
          :let [[x y] (row-center page-geometry row)]]
      [[(+ x (* character-width offset)) y]
       (min (- piece-to piece-from) (max 0 (- code-characters offset)))])))

(defn- row-in-column [{:keys [column-width] :as page-geometry} [x y]]
  (let [column-offset (- x (column-left page-geometry 0))
        column (int (Math/floor (/ column-offset (+ column-width column-gap))))]
    {:row (int (Math/floor (- (code-top page-geometry) y)))
     :column column
     :column-offset column-offset
     :within-column? (< (- column-offset (* column (+ column-width column-gap))) column-width)}))

(defn- row-at
  "nil outside the code."
  [{:keys [rows columns row-count] :as page-geometry} point]
  (let [{:keys [row column column-offset within-column?]} (row-in-column page-geometry point)
        page-row (+ (* column rows) row)]
    (when (and (<= 0 row) (< row rows)
               (<= 0 column) (< column columns)
               (not (neg? column-offset))
               within-column?
               (< page-row row-count))
      page-row)))

(defn- row-near
  "The nearest, for a drag that leaves the rows."
  [{:keys [rows columns column-width row-count] :as page-geometry} [x y]]
  (let [row (max 0 (min (dec rows) (int (Math/floor (- (code-top page-geometry) y)))))
        column-offset (- x (column-left page-geometry 0))
        column (max 0 (min (dec columns) (int (Math/floor (/ (+ column-offset (* 0.5 column-gap))
                                                                  (+ column-width column-gap))))))]
    (max 0 (min (dec row-count) (+ (* column rows) row)))))

(defn line-at
  "nil outside the code."
  [page-geometry point]
  (some->> (row-at page-geometry point) (row-place page-geometry) first))

(defn line-near [page-geometry point]
  (first (row-place page-geometry (row-near page-geometry point))))

(defn place-at
  "{:panel-line :column}, the column fractional. nil off the code unless
  `nearest?`."
  [{:keys [character-width] :as page-geometry} [x :as point] nearest?]
  (when-let [row (if nearest? (row-near page-geometry point) (row-at page-geometry point))]
    (let [[panel-line segment] (row-place page-geometry row)
          [start indent] (segment-start page-geometry panel-line segment)
          next-start (get-in page-geometry [:wraps panel-line :breaks segment])
          [row-x] (row-center page-geometry row)
          beyond-indent (- (/ (- x row-x) character-width) indent)
          ;; Left of a later row is that row's start. Left of the first is the
          ;; gutter, before the line.
          along (+ start (if (zero? segment) beyond-indent (max 0 beyond-indent)))]
      {:panel-line panel-line
       :column (if next-start (min along (- next-start 0.5)) along)})))

(defn panel-line-origin
  "{:path :line}, with :heading? on a row of no line, which names a file,
  is a seam, or, as :other-version? tells, has a line of another version."
  [files panel-line]
  (let [headings? (> (count files) 1)]
    (loop [remaining files
           first-panel-line 0]
      (when-let [{:keys [path] :as file} (first remaining)]
        (let [heading-lines (if headings? 1 0)
              next-first (+ first-panel-line heading-lines (shown-line-count file))]
          (cond
            (>= panel-line next-first) (recur (rest remaining) next-first)
            (< panel-line (+ first-panel-line heading-lines)) {:path path :line 1 :heading? true}
            :else (let [[row seam?] (offset-line file (- panel-line first-panel-line heading-lines))
                        [line own?] (line-on-row file row)]
                    (cond-> {:path path :line line}
                      (or seam? (not own?)) (assoc :heading? true)
                      (not own?) (assoc :other-version? true)))))))))

(defn origin-panel-line
  "`line` is one-based. nil when the page doesn't hold it."
  [files path line]
  (let [headings? (> (count files) 1)]
    (loop [remaining files
           first-panel-line 0]
      (when-let [file (first remaining)]
        (let [heading-lines (if headings? 1 0)
              line-count (shown-line-count file)]
          (if (= path (:path file))
            (some->> (if (:parts file) (row-of-line file line) (collections/clamp 1 line-count line))
                     (line-offset file)
                     (+ first-panel-line heading-lines))
            (recur (rest remaining) (+ first-panel-line heading-lines line-count))))))))

(defn line-point
  "[x y] at the start of the line's code on a visual, or of its first line
  when it lacks this one. A page side by side gives its rows as
  :line-rows."
  [{:keys [geometry files line-rows]} path line]
  (if-let [rows (get line-rows path)]
    (row-center geometry (get rows (dec line) (or (peek rows) 0)))
    (line-center geometry (or (origin-panel-line files path line) 0))))

(defn line-beside
  "{:path :line} of a page side by side by a point over either version. nil
  above the first line."
  [{:keys [line-rows own-side] {:keys [rows] :as geometry} :geometry} point]
  (let [row (row-near geometry point)
        pointed-side (if (even? (quot row rows)) :old :new)
        own-row (cond
                  (= own-side pointed-side) row
                  (= :old own-side) (- row rows)
                  :else (+ row rows))]
    (last (for [[path starts] (sort-by (comp first val) line-rows)
                :let [line (count (take-while #(<= % own-row) starts))]
                :when (pos? line)]
            {:path path :line line}))))

(defn line-spans
  "Centered {:x :y :width :height}, one per column. `start` and `end` are
  one-based."
  [{:keys [rows column-width] :as page-geometry} files path start end]
  (let [first-panel-line (origin-panel-line files path start)
        last-panel-line (origin-panel-line files path end)]
    (when (and first-panel-line last-panel-line)
      (for [column-rows (partition-by #(quot % rows)
                                      (range (first-row page-geometry first-panel-line)
                                             (inc (last-row page-geometry (max first-panel-line last-panel-line)))))
            :let [column (quot (first column-rows) rows)
                  top (- (code-top page-geometry) (mod (first column-rows) rows))
                  bottom (- (code-top page-geometry) (mod (last column-rows) rows) 1)]]
        {:x (+ (column-left page-geometry column) (* 0.5 column-width))
         :y (* 0.5 (+ top bottom))
         :width column-width
         :height (- top bottom)}))))

(defn named-by-path?
  "Not a page that has its namespace's name. Of several that declare the
  same one, only the first has."
  [{page-name :name declared :namespace}]
  (not= page-name declared))

(defn language-of [node]
  (:language node :plain))

(defn file-language [node path]
  (or (some #(when (= path (:path %)) (:language %)) (:files node))
      (language-of node)))

(defn primary-file
  "The one the page is named after, so a C header's page belongs to its source."
  [{:keys [id files]}]
  (or (some #(when (= id (:path %)) %) files) (first files)))

(defn primary-path [node]
  (:path (primary-file node)))

(defn directory [node]
  (source/directory-of (or (primary-path node) "")))
