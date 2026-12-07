(ns codecloud.presentation.page
  "A page's shape in local coordinates, origin at its center, y up. One
  world unit is one row of code. A line wider than a row wraps onto the
  rows below it, and long files wrap into columns. Panel lines count the
  page's lines, file headings included; rows count what it draws."
  (:require [codecloud.model.source :as source]))

(def padding
  "World units between the page's edge and its contents."
  1.4)

(def header-height
  "Height of the band at the top of a page that names the namespace."
  2.4)

(def column-gap
  "World units between columns of code."
  3.0)

(def tab-size
  "Columns between tab stops in code, the editor's usual width."
  source/tab-size)

(defn shown-line-count
  "Lines `file` takes on its page, its own or one for an empty file, so
  the caret has a line to stand on."
  [file]
  (max 1 (or (:line-count file) 0)))

(defn panel-lines
  "Lines a page shows, every file's lines, with a heading line before each
  file when the namespace spans several files."
  [files]
  (+ (reduce + 0 (map shown-line-count files))
     (if (> (count files) 1) (count files) 0)))

(defn- column-count
  "Columns for `row-count` rows of `column-width`, as many as keep the
  page no more than about one and a half times taller than wide."
  [row-count column-width]
  (let [tallest-ratio 1.6]
    (max 1 (Math/round (Math/sqrt (/ row-count (* tallest-ratio column-width)))))))

(defn- panel-wraps
  "How each wrapped line of `files` wraps, by zero-based panel line."
  [files]
  (let [headings? (> (count files) 1)]
    (loop [remaining files
           first-panel-line 0
           wraps (sorted-map)]
      (if-let [file (first remaining)]
        (let [start (+ first-panel-line (if headings? 1 0))]
          (recur (rest remaining)
                 (+ start (shown-line-count file))
                 (reduce-kv (fn [result line wrapping] (assoc result (+ start (dec line)) wrapping))
                            wraps
                            (:wrapped-lines file))))
        wraps))))

(defn- places-of-wraps
  "{:line :first-row :extra} of each wrapped panel line in order: the row
  it starts on and the rows it takes past its first."
  [wraps]
  (loop [remaining (seq wraps)
         rows-added 0
         placed []]
    (if-let [[line {:keys [breaks]}] (first remaining)]
      (recur (rest remaining)
             (+ rows-added (count breaks))
             (conj placed {:line line :first-row (+ line rows-added) :extra (count breaks)}))
      placed)))

(defn geometry
  "Layout of a page for `files`. A page being edited keeps
  `fixed-columns`, so its rows never jump between columns as it grows."
  ([files character-width] (geometry files character-width nil))
  ([files character-width fixed-columns]
   (let [;; Short files still read as pages, and longer lines wrap.
         shortest-column 24
         line-count (max 1 (panel-lines files))
         wraps (panel-wraps files)
         placed-wraps (places-of-wraps wraps)
         row-count (+ line-count (reduce + 0 (map :extra placed-wraps)))
         longest-line (reduce max 0 (map #(:longest-line % 80) files))
         code-characters (max shortest-column (min source/wrap-width longest-line))
         largest-line-number (reduce max 1 (map #(:line-count % 0) files))
         gutter-characters (+ 2 (max 3 (count (str largest-line-number))))
         column-width (* character-width (+ gutter-characters code-characters))
         columns (or fixed-columns (column-count row-count column-width))
         rows (int (Math/ceil (/ row-count columns)))
         width (+ (* 2 padding) (* columns column-width) (* (dec columns) column-gap))
         height (+ (* 2 padding) header-height rows)]
     {:line-count line-count
      :row-count row-count
      ;; What text and minimaps are drawn for, cheap to compare each frame.
      :shape-key (hash [row-count columns code-characters gutter-characters character-width wraps])
      :wraps wraps
      :wrapped-rows placed-wraps
      :columns columns
      :rows rows
      :code-characters code-characters
      :gutter-characters gutter-characters
      :character-width character-width
      :column-width column-width
      :width width
      :height height
      :radius (* 0.5 (Math/sqrt (+ (* width width) (* height height))))})))

(defn- last-placed
  "The last of the wrapped lines `placed`, in order, for which `wanted?`
  holds, it holding for a first stretch of them, or nil."
  [placed wanted?]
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
  "Zero-based row on which panel line `panel-line` starts, below the rows
  the wrapped lines above it take."
  [{:keys [wrapped-rows]} panel-line]
  (if-let [{:keys [line extra] wrapped-first :first-row} (last-placed wrapped-rows #(< (:line %) panel-line))]
    (+ panel-line (- wrapped-first line) extra)
    panel-line))

(defn row-place
  "[panel-line segment] that zero-based row `row` shows: the line, and
  which of its rows, 0 for its first."
  [{:keys [wrapped-rows]} row]
  (if-let [{:keys [line extra] wrapped-first :first-row} (last-placed wrapped-rows #(<= (:first-row %) row))]
    (if (<= row (+ wrapped-first extra))
      [line (- row wrapped-first)]
      [(- row (- wrapped-first line) extra) 0])
    [row 0]))

(defn last-row
  "Zero-based row on which panel line `panel-line` ends."
  [page-geometry panel-line]
  (+ (first-row page-geometry panel-line)
     (count (get-in page-geometry [:wraps panel-line :breaks]))))

(defn code-top
  "Page-local y of the top edge of the first code row."
  [{:keys [height]}]
  (- (/ height 2) padding header-height))

(defn column-left
  "Page-local x of the left edge of column `column`, where its line
  numbers start."
  [{:keys [width column-width]} column]
  (+ (- (/ width 2)) padding (* column (+ column-width column-gap))))

(defn row-center
  "Page-local [x y] at the start of the code of zero-based row `row`,
  halfway up it."
  [{:keys [rows gutter-characters character-width] :as page-geometry} row]
  (let [column (quot row rows)
        in-column (mod row rows)]
    [(+ (column-left page-geometry column) (* gutter-characters character-width))
     (- (code-top page-geometry) in-column 0.5)]))

(defn line-center
  "Page-local [x y] at the start of the code of zero-based panel line
  `panel-line`, halfway up its first row."
  [page-geometry panel-line]
  (row-center page-geometry (first-row page-geometry panel-line)))

(defn- segment-start
  "The column of panel line `panel-line` at which its row `segment`
  starts, and the indent that row's code begins after."
  [page-geometry panel-line segment]
  (let [{:keys [breaks indent]} (get-in page-geometry [:wraps panel-line])]
    (if (zero? segment) [0 0] [(nth breaks (dec segment)) indent])))

(defn column-point
  "Page-local [x y] of column `column` of panel line `panel-line`, on the
  row of the line that holds it, halfway up that row. A column where the
  line wraps starts the next row."
  [{:keys [character-width] :as page-geometry} panel-line column]
  (let [segment (count (take-while #(<= % column) (get-in page-geometry [:wraps panel-line :breaks])))
        [start indent] (segment-start page-geometry panel-line segment)
        [x y] (row-center page-geometry (+ (first-row page-geometry panel-line) segment))]
    [(+ x (* character-width (+ indent (- column start)))) y]))

(defn row-pieces
  "Columns `from` to `to` of panel line `panel-line` cut where the line
  wraps: {:row :from :to :offset} for each piece, the row it draws on, its
  columns along the line, and the column of the row where it starts, past
  the row's indent."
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
  "Where columns `from` to `to` of panel line `panel-line` draw, cut where
  the line wraps: [[x y] width] for each piece, x at its left edge, y
  halfway up its row, and width in columns, kept within the row. An empty
  span is one piece of no width at `from`."
  [{:keys [code-characters character-width] :as page-geometry} panel-line from to]
  (if (>= from to)
    [[(column-point page-geometry panel-line from) 0]]
    (for [{:keys [row offset] piece-from :from piece-to :to} (row-pieces page-geometry panel-line from to)
          :let [[x y] (row-center page-geometry row)]]
      [[(+ x (* character-width offset)) y]
       (min (- piece-to piece-from) (max 0 (- code-characters offset)))])))

(defn- row-in-column
  "Zero-based row under the page-local point [x y] counted down a column,
  the column, and whether the point lies within the column's width."
  [{:keys [column-width] :as page-geometry} [x y]]
  (let [column-offset (- x (column-left page-geometry 0))
        column (int (Math/floor (/ column-offset (+ column-width column-gap))))]
    {:row (int (Math/floor (- (code-top page-geometry) y)))
     :column column
     :column-offset column-offset
     :within-column? (< (- column-offset (* column (+ column-width column-gap))) column-width)}))

(defn row-at
  "Zero-based row under the page-local point [x y], or nil when the point
  is outside every column of code."
  [{:keys [rows columns row-count] :as page-geometry} point]
  (let [{:keys [row column column-offset within-column?]} (row-in-column page-geometry point)
        page-row (+ (* column rows) row)]
    (when (and (<= 0 row) (< row rows)
               (<= 0 column) (< column columns)
               (not (neg? column-offset))
               within-column?
               (< page-row row-count))
      page-row)))

(defn row-near
  "Zero-based row nearest the page-local point [x y], within the page's
  code, for a drag that leaves the rows."
  [{:keys [rows columns column-width row-count] :as page-geometry} [x y]]
  (let [row (max 0 (min (dec rows) (int (Math/floor (- (code-top page-geometry) y)))))
        column-offset (- x (column-left page-geometry 0))
        column (max 0 (min (dec columns) (int (Math/floor (/ (+ column-offset (* 0.5 column-gap))
                                                                  (+ column-width column-gap))))))]
    (max 0 (min (dec row-count) (+ (* column rows) row)))))

(defn line-at
  "Zero-based panel line under the page-local point [x y], or nil when the
  point is outside every column of code."
  [page-geometry point]
  (some->> (row-at page-geometry point) (row-place page-geometry) first))

(defn line-near
  "Zero-based panel line nearest the page-local point [x y], within the
  page's code, for a drag that leaves the rows."
  [page-geometry point]
  (first (row-place page-geometry (row-near page-geometry point))))

(defn place-at
  "{:panel-line :column} under the page-local point [x y]: the line on
  the row there and its fractional column, counted along the line past the
  row's indent. A point past the end of a row that the line wraps from
  stays on that row. Nil off the code, unless `nearest?` takes the nearest
  row."
  [{:keys [character-width] :as page-geometry} [x :as point] nearest?]
  (when-let [row (if nearest? (row-near page-geometry point) (row-at page-geometry point))]
    (let [[panel-line segment] (row-place page-geometry row)
          [start indent] (segment-start page-geometry panel-line segment)
          next-start (get-in page-geometry [:wraps panel-line :breaks segment])
          [row-x] (row-center page-geometry row)
          beyond-indent (- (/ (- x row-x) character-width) indent)
          ;; Left of a later row's text is that row's start; left of the
          ;; first row is the gutter, before the line.
          along (+ start (if (zero? segment) beyond-indent (max 0 beyond-indent)))]
      {:panel-line panel-line
       :column (if next-start (min along (- next-start 0.5)) along)})))

(defn panel-line-origin
  "{:path :line} that zero-based panel line `panel-line` shows, with
  :heading? true on the line naming a file, or nil past the end."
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
            :else {:path path :line (inc (- panel-line first-panel-line heading-lines))}))))))

(defn origin-panel-line
  "Zero-based panel line showing one-based `line` of the file at `path`,
  or nil when the page does not hold it."
  [files path line]
  (let [headings? (> (count files) 1)]
    (loop [remaining files
           first-panel-line 0]
      (when-let [file (first remaining)]
        (let [heading-lines (if headings? 1 0)
              line-count (shown-line-count file)]
          (if (= path (:path file))
            (+ first-panel-line heading-lines (dec (max 1 (min line line-count))))
            (recur (rest remaining) (+ first-panel-line heading-lines line-count))))))))

(defn line-spans
  "Page-local rectangles {:x :y :width :height}, centered, covering the
  rows of one-based lines `start` to `end` of `path`, one per column they
  fall in."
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
  "True for a page named by its path, as a script without a namespace and
  a file of another language are."
  [{:keys [kind]}]
  (contains? #{:script :module} kind))

(defn language-of
  "A page's language, plain text for a page that names none."
  [node]
  (:language node :plain))

(defn file-language
  "The language of the file at `path` on page `node`, else the page's."
  [node path]
  (or (some #(when (= path (:path %)) (:language %)) (:files node))
      (language-of node)))

(defn primary-file
  "The file a page is named after, else its first: a C header's page is
  its source file's."
  [{:keys [id files]}]
  (or (some #(when (= id (:path %)) %) files) (first files)))

(defn directory
  "The folder of a page's primary file, relative to the cloud's root."
  [node]
  (source/directory-of (or (:path (primary-file node)) "")))
