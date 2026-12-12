(ns codecloud.render.editing-view
  "Editing on a page in the cloud: relexing only what an edit changed,
  drawing the caret, selection, and matching brackets, and finding the text
  position under the pointer."
  (:require [codecloud.languages.lexer :as lexer]
            [codecloud.languages.lexicons :as lexicons]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.inspection :as inspection]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.shown :as shown]
            [codecloud.render.pages :as pages]
            [codecloud.render.planes :as planes]
            [codecloud.render.text :as text]))

;; The text of edited pages

(defn- buffer-tokens
  "Token lines of a buffer's lines, lexed again from the last lexing only
  where the lines changed. `cache` maps paths to lexing results."
  [cache path language-id lines]
  (let [previous (get @cache path)
        lexed (cond
                (and previous (identical? lines (:lines previous))) previous
                (and previous (= language-id (:language-id previous))) (lexer/retokenized previous lines)
                :else (assoc (lexer/tokenized (lexicons/lexicon-for language-id) lines) :language-id language-id))]
    (when-not (identical? lexed previous)
      (swap! cache assoc path (assoc lexed :language-id language-id)))
    (:tokens lexed)))

(defn edited-source
  "The source of page `node` with the text of files that have buffers in
  place of `files`, as {:source-key :lines}, or nil when none of its files
  has a buffer. Built once for each change of its inputs."
  [{:keys [frame]} namespace-id node files buffers]
  (let [node-files (:files node)
        page-buffers (map #(get buffers (:path %)) node-files)]
    (when (some some? page-buffers)
      (let [inputs (-> [files] (into (map :lines) page-buffers) (into (map :base-key) node-files))
            {cached-inputs :inputs cached-source :source} (get-in @frame [:edited-sources namespace-id])]
        (if (and cached-source (= (count inputs) (count cached-inputs)) (every? true? (map identical? inputs cached-inputs)))
          cached-source
          (let [cache (or (:edit-lexing @frame) (let [created (atom {})] (swap! frame assoc :edit-lexing created) created))
                text-of (fn [path] (some #(when (= path (:path %)) (:text %)) files))
                lines (pages/panel-lines node-files
                                         (fn [{:keys [path language]}]
                                           (let [language-id (or language :plain)]
                                             (if-let [{buffer-lines :lines} (get buffers path)]
                                               (buffer-tokens cache path language-id buffer-lines)
                                               (text/tokenize-source language-id (or (text-of path) ""))))))
                source {:source-key (shown/drawn-source-key [:edited namespace-id (mapv #(vector (:epoch %) (:revision %)) (remove nil? page-buffers))]
                                                      node)
                        :lines lines}]
            (swap! frame assoc-in [:edited-sources namespace-id] {:inputs inputs :source source})
            source))))))

(defn buffer-token-lines
  "The token lines of `buffer` as last lexed for drawing its page, or nil
  when they were lexed from other lines."
  [{:keys [frame]} {:keys [path lines]}]
  (when-let [cache (:edit-lexing @frame)]
    (let [entry (get @cache path)]
      (when (identical? lines (:lines entry))
        (:tokens entry)))))

(defn forget-settled!
  "Drops what the frame keeps for pages and files that no longer have
  buffers."
  [{:keys [frame]} buffers]
  (when-let [cache (:edit-lexing @frame)]
    (swap! cache #(select-keys % (keys buffers))))
  (when (empty? buffers)
    (swap! frame dissoc :edited-sources)))

;; Positions on a page

(defn- line-text [{:keys [lines]} line]
  (get lines line ""))

(defn- pointed-place
  "[line visual] under the page-local point `local` in file `path`: the
  zero-based line and the fractional screen column along it, whichever of
  the line's rows the point is on. Nil off the file's code, unless
  `nearest?` takes the nearest row."
  [page-object local path nearest?]
  (let [{:keys [geometry files]} (:visual page-object)
        {:keys [panel-line column]} (page/place-at geometry local nearest?)
        origin (when panel-line (page/panel-line-origin files panel-line))]
    (when (and origin (= path (:path origin)) (not (:heading? origin)))
      [(dec (:line origin)) column])))

(defn text-position
  "Zero-based [line column] in the buffer at the page-local point `local`,
  the gap between characters nearest it, or nil off its file; with
  `nearest?`, a point beside it lands on the file's nearest end."
  [page-object local buffer nearest?]
  (let [{:keys [geometry files]} (:visual page-object)
        path (:path buffer)]
    (if-let [[line visual] (pointed-place page-object local path nearest?)]
      [line (editing-state/column-at-visual (line-text buffer line) (max 0 (js/Math.round visual)) page/tab-size)]
      (when nearest?
        (let [panel-line (page/line-near geometry local)
              first-panel-line (page/origin-panel-line files path 1)]
          (if (and first-panel-line panel-line (< panel-line first-panel-line))
            [0 0]
            (let [last-line (dec (count (:lines buffer)))]
              [last-line (count (line-text buffer last-line))])))))))

(defn character-position
  "Zero-based [line column] of the character drawn under the page-local
  point `local` in file `path`, whose lines are `token-lines`, or nil off
  its code."
  [page-object local path token-lines]
  (when-let [[line visual] (pointed-place page-object local path false)]
    (when (>= visual 0)
      [line (inspection/character-at-visual (inspection/line-text token-lines line) (js/Math.floor visual) page/tab-size)])))

(defn local-line-point
  "Page-local [x y] of the start of zero-based screen column `visual` on
  line `line` of `path`, halfway up the row of the line that holds it."
  [{:keys [geometry files]} path line visual]
  (page/column-point geometry (page/origin-panel-line files path (inc line)) visual))

(defn local-line-spans
  "Where screen columns `from` to `to` of line `line` of `path` draw, one
  piece for each row of the line they reach: [[left y] width], width in
  columns."
  [{:keys [geometry files]} path line from to]
  (page/column-spans geometry (page/origin-panel-line files path (inc line)) from to))

;; Drawing the caret and the selection

(defn create-layer
  "Meshes for the caret, the selection, and the two brackets matching at
  the caret, kept while editing goes on."
  []
  {:caret (planes/overlay-mesh)
   :selection (atom [])
   :brackets [(planes/overlay-mesh) (planes/overlay-mesh)]})

(defn- hide-all! [{:keys [^js caret selection brackets]}]
  (set! (.-visible caret) false)
  (doseq [^js mesh (concat @selection brackets)] (set! (.-visible mesh) false)))

(defn- selection-spans
  "[line from-visual to-visual] for each line the selection covers, the
  newline at a line's end shown as half a column."
  [{:keys [lines] :as buffer}]
  (let [[[start-line start-column] [end-line end-column]] (editing-state/ordered buffer)]
    (for [line (range start-line (inc end-line))
          :let [text (get lines line "")
                from (editing-state/visual-column text (if (= line start-line) start-column 0) page/tab-size)
                to (editing-state/visual-column text (if (= line end-line) end-column (count text)) page/tab-size)]]
      [line from (if (< line end-line) (+ to 0.5) to)])))

(defn- draw-brackets!
  "Marks the bracket beside the caret and its partner, tinted when they
  match and in the error color when they do not. Nothing is marked while
  text is selected."
  [{:keys [brackets]} {:keys [^js group visual opacity]} buffer token-lines theme-name]
  (let [bracket-reach 400
        {:keys [character-width]} (:geometry visual)
        pair (when (and token-lines (not (editing-state/selected? buffer)))
               (editing-state/bracket-pair token-lines (:caret buffer) bracket-reach))
        marks (when pair
                (keep (fn [[position width]] (when position [position width]))
                      [[(:open pair) (:open-width pair)] [(:close pair) 1]]))
        [color-key strength] (if (:matched? pair) [:bracket-match 0.75] [:problem-error 0.45])]
    (doseq [[^js mesh mark] (map vector brackets (concat marks (repeat nil)))]
      (if-let [[[line column] width] mark]
        (let [visual-column (editing-state/visual-column (line-text buffer line) column page/tab-size)
              [left y] (local-line-point visual (:path buffer) line visual-column)
              mark-width (* character-width width)]
          (planes/adopt! group mesh)
          (.set (.-position mesh) (+ left (* 0.5 mark-width)) y 0.02)
          (.set (.-scale mesh) mark-width 0.92 1)
          (planes/set-color! mesh (color/oklch->rgb (palette/color-of theme-name color-key)) (* strength opacity)))
        (set! (.-visible mesh) false)))))

(defn update-caret!
  "Draws the caret, selection, and matching brackets on the page being
  edited. The caret blinks while the keyboard is in the page and rests
  faint where typing resumes while it is elsewhere."
  [layer {:keys [page-object buffer token-lines theme-name code-colors focused? since-change viewport]}]
  (if-not (and page-object buffer (> (:text-share page-object) 0.4))
    (hide-all! layer)
    (let [{:keys [^js group visual pixels-per-unit opacity screen-y]} page-object
          {:keys [character-width]} (:geometry visual)
          path (:path buffer)
          blink-period 1060
          steady-after-change 500
          most-spans 400
          ;; The caret is at least a pixel and a half wide.
          caret-width (max 0.09 (/ 1.5 (max 1 pixels-per-unit)))
          ;; The share of its full strength a caret rests at while the
          ;; keyboard is elsewhere.
          resting-share 0.45
          caret-opacity (cond
                          (not focused?) (* resting-share opacity)
                          (or (< since-change steady-after-change)
                              (< (mod since-change blink-period) (* 0.5 blink-period))) (min 1 (* 1.2 opacity))
                          :else 0)
          [caret-line caret-column] (:caret buffer)
          caret-visual (editing-state/visual-column (line-text buffer caret-line) caret-column page/tab-size)
          [caret-x caret-y] (local-line-point visual path caret-line caret-visual)
          ^js caret (:caret layer)
          on-screen? (fn [[_ local-y]]
                       (let [screen (- screen-y (* pixels-per-unit local-y))
                             margin pixels-per-unit]
                         (< (- margin) screen (+ (:height viewport) margin))))
          pieces (when (editing-state/selected? buffer)
                   (->> (selection-spans buffer)
                        (mapcat (fn [[line from to]] (local-line-spans visual path line from to)))
                        (filter (fn [[point]] (on-screen? point)))
                        (take most-spans)))]
      (planes/adopt! group caret)
      (.set (.-position caret) caret-x caret-y 0.04)
      (.set (.-scale caret) caret-width 0.92 1)
      (planes/set-color! caret (color/hex->rgb (:color (code-colors/style code-colors theme-name :caret)))
                  caret-opacity)
      (doseq [[index [[left y] columns]] (map-indexed vector pieces)]
        (let [^js mesh (planes/pooled-mesh! (:selection layer) index)
              width (* character-width columns)]
          (planes/adopt! group mesh)
          (.set (.-position mesh) (+ left (* 0.5 width)) y 0.01)
          (.set (.-scale mesh) (max 0.001 width) 1 1)
          (planes/set-color! mesh (color/oklch->rgb (palette/color-of theme-name :selection)) (* 0.55 opacity))))
      (doseq [^js mesh (drop (count pieces) @(:selection layer))]
        (set! (.-visible mesh) false))
      (draw-brackets! layer page-object buffer token-lines theme-name))))

(defn line-screen-point
  "CSS pixel position on screen of zero-based screen column `visual` on
  line `line` of `path`, halfway up the line, or nil when the page does
  not show that line, as one showing its committed text does not."
  [{:keys [visual screen-x screen-y pixels-per-unit]} path line visual-column]
  (when (and visual (not (:committed? visual)) (page/origin-panel-line (:files visual) path (inc line)))
    (let [[x y] (local-line-point visual path line visual-column)]
      [(+ screen-x (* pixels-per-unit x)) (- screen-y (* pixels-per-unit y))])))

(defn caret-screen-point
  "CSS pixel position of the caret on screen, for placing the keyboard's
  input beside it, or nil."
  [page-object buffer]
  (when buffer
    (let [[line column] (:caret buffer)]
      (line-screen-point page-object (:path buffer) line
                         (editing-state/visual-column (line-text buffer line) column page/tab-size)))))
