(ns codecloud.presentation.slide
  "The code on a tour's slide: a page for each piece of it, one above the
  other, scaled to fit the left half of the board."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.source :as source]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.scene :as scene]))

(def ^:private seam-row
  {:tokens [[:comment "⋯"]] :number nil :bracket-depth 0})

;; The pages of the slide

(defn page-id
  "Of a piece, which is [depth index], the depth being how many
  definitions were looked up on the way to it."
  [slide piece]
  (into [slide] piece))

(defn piece-of-page [page-id]
  (subvec page-id 1))

(defn edited-page-id
  "Of the page the caret is on, on the slide or in the cloud."
  [{:keys [editing tour]}]
  (if-let [piece (:piece editing)]
    (page-id (:slide tour) piece)
    (:namespace-id editing)))

(defn shortened
  "The first lines of each piece, or of what changes in it, for a small
  picture of the slide."
  [pieces most-lines]
  (let [lines-each (quot most-lines (max 1 (count (filter :lines pieces))))]
    (mapv (fn [{:keys [parts changes] :as piece}]
            (cond-> piece parts (assoc :parts (excerpt/first-lines (or (seq changes) parts) lines-each))))
          pieces)))

;; The pages that show it

(defn lines-of
  "The file's, or with `proposed?` those it would have after its change."
  [{:keys [lines sides side-now]} proposed?]
  (if sides (get sides (if proposed? :new side-now)) lines))

(defn tokenized
  "The colors of a piece's `lines` on one side, :old or :new, up to
  `line-count`. The default for `pages`."
  [{:keys [language]} _side lines line-count]
  (highlight/tokenize-lines language (subvec lines 0 line-count)))

(defn- rows
  "The lines shown, colored, with a seam where some are left out."
  [{:keys [language lines parts lit sides side-now syntax-tokens semantic-tokens] file-rows :rows :as piece} tokenize]
  (let [family (catalog/language-family language)
        ;; Nothing past the last line shown changes how it is colored.
        [_ last-shown] (peek parts)
        shown-rows (if file-rows
                     (subvec file-rows 0 last-shown)
                     (mapv (fn [index] {:side :new :index index :number (inc index)}) (range last-shown)))
        colored (fn [side side-lines]
                  (let [line-count (transduce (comp (filter #(= side (:side %))) (map (comp inc :index))) max 0 shown-rows)
                        as-now? (= side (or side-now :new))]
                    (highlight/colored
                     (cond-> (tokenize piece side side-lines line-count)
                       (and as-now? syntax-tokens) (editor-features/with-syntax-kinds syntax-tokens)
                       (and as-now? semantic-tokens) (editor-features/with-semantic-kinds semantic-tokens)))))
        colored-sides {:old (colored :old (get sides :old [])) :new (colored :new (get sides :new lines))}
        lit? (into #{} (mapcat (fn [[from to]] (range from (inc to)))) lit)]
    (page/rows-of-parts (into []
                              (map-indexed (fn [index row]
                                             (cond-> (highlight/marked-line row colored-sides family)
                                               (and (lit? (inc index)) (not (:change row))) (assoc :change :lit))))
                              shown-rows)
                        parts
                        seam-row)))

(defn look-of
  "As the page is named and edged in the cloud. The default for `pages`."
  [{:keys [working-snapshot dirty-paths] :as state} {:keys [namespace-id path]} character-width]
  (cond
    namespace-id (let [bases (scene/page-bases working-snapshot :folders #{namespace-id} character-width nil)]
                   (get (scene/page-visuals working-snapshot state bases) namespace-id))
    (seq path) {:prefix (subs path 0 (- (count path) (count (source/file-name path))))
                :leaf (source/file-name path)
                :dirty? (contains? dirty-paths path)}
    :else {:prefix "" :leaf "Example"}))

(defn- as-proposed
  "A page's visual, its lines being those that its change proposes."
  [visual]
  (update-in visual [:files 0] (fn [{:keys [proposed-rows] :as file}] (assoc file :line-rows proposed-rows))))

(defn pages
  "[{:id :piece :rows :visual}] for the pieces that have their text, as wide
  as the widest. Lines longer than `wrap-width` columns wrap. Where a
  change is open, the visual has as :proposed the one whose lines are those
  that the change proposes. Who shows them again and again gives functions
  that remember what `tokenized` and `look-of` gave before."
  [{:keys [tour] :as state} slide found wrap-width character-width
   & {:keys [tokenize look] :or {tokenize tokenized look look-of}}]
  (let [shown (keep-indexed (fn [index {:keys [lines parts] :as piece}]
                              (when lines
                                (assoc piece
                                       :id (page-id slide [(count (:asides tour)) index])
                                       :measures (excerpt/measures lines parts wrap-width))))
                            found)
        widest (reduce max 0 (map (comp :longest-line :measures) shown))]
    (for [{:keys [id path parts measures] :as piece} shown
          :let [file (assoc measures :path path :parts parts :longest-line widest
                            :line-rows (:line-rows piece) :proposed-rows (:proposed-rows piece))
                named (look state piece character-width)
                visual (assoc named
                              :id id
                              :files [file]
                              :geometry (page/geometry [file] character-width 1)
                              :color-spec (assoc (:color-spec named) :paper? true))]]
      {:id id
       :piece piece
       :rows (rows piece tokenize)
       :visual (cond-> visual (:proposed-rows piece) (assoc :proposed (as-proposed visual)))})))

;; Fitting the board

(defn line-limits
  "{:least :most} pixels to a line, about the editor's own."
  [editor-line-pixels]
  (let [least-share 0.72
        most-share 1.5]
    {:least (* least-share editor-line-pixels) :most (* most-share editor-line-pixels)}))

(defn wrap-width
  "Columns of code that fit across the area at the smallest size."
  [area {:keys [least]} character-width]
  (let [gutter-characters 7
        fewest 24
        units (- (/ (:width area) least) (* 2 page/padding))]
    (max fewest (min source/wrap-width (- (int (Math/floor (/ units character-width))) gutter-characters)))))

(defn fitted
  "{:pixels :centers :scroll :most-scroll :left :top}: pixels to a line,
  each page's [x y] on screen, how far code too long for the area is
  scrolled and can be, in pixels, and where it starts. Lines are a whole
  number of the screen's pixels tall and start on one, `screen-pixel` being
  its size, which keeps code as crisp as an editor's. The limits have a
  :left and :top to hold code there, while there is room, as when it is
  typed in, and else it stands in the middle."
  [geometries {:keys [left top width height]} {:keys [least most] held-left :left held-top :top} scroll screen-pixel]
  (let [gap 1.6
        ;; For a size held, which is whole already.
        rounding-slack 1e-6
        widest (reduce max 1 (map :width geometries))
        tall (+ (reduce + (map :height geometries)) (* gap (dec (count geometries))))
        whole (min most (/ width widest) (/ height tall))
        fitting (if (>= whole least) whole (max least (min most (/ width widest))))
        pixels (* screen-pixel (max 1 (Math/floor (+ rounding-slack (/ fitting screen-pixel)))))
        on-screen-pixel (fn [center code-offset]
                          (- (* screen-pixel (Math/round (double (/ (+ center code-offset) screen-pixel)))) code-offset))
        most-scroll (max 0 (- (* pixels tall) height))
        scroll (collections/clamp 0 most-scroll scroll)
        placed (fn [start size code-size held]
                 (let [room (max 0 (- size code-size))]
                   (+ start (if held (max 0 (min room (- held start))) (* 0.5 room)))))
        code-left (placed left width (* pixels widest) held-left)
        code-top (placed top height (* pixels tall) held-top)
        start (- code-top scroll)
        tops (reductions + 0 (map #(+ gap (:height %)) geometries))]
    {:pixels pixels
     :scroll scroll
     :most-scroll most-scroll
     :left code-left
     :top code-top
     :centers (mapv (fn [{page-height :height :as geometry} page-top]
                      [(on-screen-pixel (+ code-left (* 0.5 pixels widest)) (* pixels (page/column-left geometry 0)))
                       (on-screen-pixel (+ start (* pixels (+ page-top (* 0.5 page-height))))
                                        (- (* pixels (page/code-top geometry))))])
                    geometries
                    tops)}))

(defn scroll-to-show
  "Of `fitted` code, so the line whose middle is `y` pixels down the screen
  has `lines-around` it, from its middle."
  [{:keys [pixels scroll most-scroll]} {:keys [top height]} y lines-around]
  (let [room (* pixels lines-around)
        above (- (+ top room) y)
        below (- y (- (+ top height) room))]
    (max 0 (min most-scroll (cond
                              (pos? above) (- scroll above)
                              (pos? below) (+ scroll below)
                              :else scroll)))))
