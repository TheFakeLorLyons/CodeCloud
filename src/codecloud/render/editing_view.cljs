(ns codecloud.render.editing-view
  "The caret, selection, and brackets of the page being edited, its colors,
  and the text position under the pointer."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]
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

(defn relexed!
  "The tokens of `lines`, reading only what changed since last time. `cache`
  is an atom, and `cache-key` the file's in it."
  [cache cache-key language-id lines]
  (let [previous (get @cache cache-key)
        lexed (cond
                (and previous (identical? lines (:lines previous))) previous
                (and previous (= language-id (:language-id previous))) (lexer/retokenized previous lines)
                :else (assoc (lexer/tokenized (catalog/lexicon-for language-id) lines) :language-id language-id))]
    (when-not (identical? lexed previous)
      (swap! cache assoc cache-key (assoc lexed :language-id language-id)))
    (:tokens lexed)))

(defn buffer-tokens [{:keys [frame]} path language-id lines]
  (relexed! (or (:edit-lexing @frame)
                (let [created (atom {})] (swap! frame assoc :edit-lexing created) created))
            path language-id lines))

(defn edited-source
  "{:source-key :lines}, or nil when the page has no buffer."
  [{:keys [frame] :as app} namespace-id node files buffers]
  (let [node-files (:files node)
        page-buffers (map #(get buffers (:path %)) node-files)]
    (when (some some? page-buffers)
      (let [inputs (-> [files] (into (map :lines) page-buffers) (into (map :base-key) node-files))
            {cached-inputs :inputs cached-source :source} (get-in @frame [:edited-sources namespace-id])]
        (if (collections/same-values? inputs cached-inputs)
          cached-source
          (let [text-of (fn [path] (some #(when (= path (:path %)) (:text %)) files))
                lines (pages/panel-lines node-files
                                         (fn [{:keys [path language]}]
                                           (let [language-id (or language :plain)]
                                             (if-let [{buffer-lines :lines} (get buffers path)]
                                               (buffer-tokens app path language-id buffer-lines)
                                               (text/tokenize-source language-id (or (text-of path) ""))))))
                source {:source-key (shown/drawn-source-key [:edited namespace-id (mapv #(vector (:epoch %) (:revision %)) (remove nil? page-buffers))]
                                                      node)
                        :lines lines}]
            (swap! frame assoc-in [:edited-sources namespace-id] {:inputs inputs :source source})
            source))))))

(defn buffer-token-lines
  "nil when the page was drawn from other lines."
  [{:keys [frame]} {:keys [path lines]}]
  (when-let [cache (:edit-lexing @frame)]
    (let [entry (get @cache path)]
      (when (identical? lines (:lines entry))
        (:tokens entry)))))

(defn forget-settled!
  "Drops what is kept for files without a buffer."
  [{:keys [frame]} buffers]
  (when-let [cache (:edit-lexing @frame)]
    (swap! cache #(select-keys % (keys buffers))))
  (when (empty? buffers)
    (swap! frame dissoc :edited-sources)))

;; Positions on a page

(defn- line-text [{:keys [lines]} line]
  (get lines line ""))

(defn- pointed-place
  "[line visual], the column fractional. nil off the code unless `nearest?`."
  [page-object local path nearest?]
  (let [{:keys [geometry files]} (:visual page-object)
        {:keys [panel-line column]} (page/place-at geometry local nearest?)
        origin (when panel-line (page/panel-line-origin files panel-line))]
    (when (and origin (= path (:path origin)) (not (:heading? origin)))
      [(dec (:line origin)) column])))

(defn text-position
  "The gap between characters, zero-based [line column]. nil off the file
  unless `nearest?`."
  [page-object local buffer nearest?]
  (let [{:keys [geometry files]} (:visual page-object)
        path (:path buffer)]
    (if-let [[line visual] (pointed-place page-object local path nearest?)]
      [line (editing-state/column-at-visual (line-text buffer line) (max 0 (js/Math.round visual)) page/tab-size)]
      (when nearest?
        (let [panel-line (page/line-near geometry local)
              first-panel-line (page/origin-panel-line files path 1)
              origin (page/panel-line-origin files panel-line)]
          (cond
            ;; On a row without a line of the file, such as a seam.
            (= path (:path origin)) [(dec (:line origin)) 0]
            (and first-panel-line (< panel-line first-panel-line)) [0 0]
            :else (let [last-line (dec (count (:lines buffer)))]
                    [last-line (count (line-text buffer last-line))])))))))

(defn character-position
  "The character, zero-based [line column], or nil."
  [page-object local path token-lines]
  (when-let [[line visual] (pointed-place page-object local path false)]
    (when (>= visual 0)
      [line (inspection/character-at-visual (inspection/line-text token-lines line) (js/Math.floor visual) page/tab-size)])))

(defn local-line-point
  "Page-local [x y] of screen column `visual`, halfway up its row. nil for a
  line that the page leaves out."
  [{:keys [geometry files]} path line visual]
  (when-let [panel-line (page/origin-panel-line files path (inc line))]
    (page/column-point geometry panel-line visual)))

(defn local-line-spans
  "[[[left y] width]] for each row the columns reach."
  [{:keys [geometry files]} path line from to]
  (when-let [panel-line (page/origin-panel-line files path (inc line))]
    (page/column-spans geometry panel-line from to)))

(defn caret-point
  "Page-local, or nil."
  [visual {:keys [path] :as buffer}]
  (let [[line column] (:caret buffer)]
    (local-line-point visual path line (editing-state/visual-column (line-text buffer line) column page/tab-size))))

;; Drawing the caret and the selection

(defn create-layer
  "Meshes for the caret, the selection, and two brackets."
  []
  {:caret (planes/overlay-mesh)
   :selection (atom [])
   :brackets [(planes/overlay-mesh) (planes/overlay-mesh)]})

(defn- hide-all! [{:keys [^js caret selection brackets]}]
  (set! (.-visible caret) false)
  (doseq [^js mesh (concat @selection brackets)] (set! (.-visible mesh) false)))

(defn- selection-spans
  "[[line from-visual to-visual]]. A selected newline is half a column wide."
  [{:keys [lines] :as buffer}]
  (let [[[start-line start-column] [end-line end-column]] (editing-state/ordered buffer)]
    (for [line (range start-line (inc end-line))
          :let [text (get lines line "")
                from (editing-state/visual-column text (if (= line start-line) start-column 0) page/tab-size)
                to (editing-state/visual-column text (if (= line end-line) end-column (count text)) page/tab-size)]]
      [line from (if (< line end-line) (+ to 0.5) to)])))

(defn- draw-brackets!
  "None while text is selected."
  [{:keys [brackets]} {:keys [^js group visual opacity]} buffer token-lines theme-name]
  (let [bracket-reach 400
        {:keys [character-width]} (:geometry visual)
        pair (when (and token-lines (not (editing-state/selected? buffer)))
               (editing-state/bracket-pair token-lines (:caret buffer) bracket-reach))
        mark (fn [[line column] width]
               (when-let [point (when line
                                  (local-line-point visual (:path buffer) line
                                                    (editing-state/visual-column (line-text buffer line) column page/tab-size)))]
                 [point (* character-width width)]))
        marks (when pair (keep identity [(mark (:open pair) (:open-width pair)) (mark (:close pair) 1)]))
        [color-key strength] (if (:matched? pair) [:bracket-match 0.75] [:problem-error 0.45])]
    (doseq [[^js mesh [[left y] mark-width]] (map vector brackets (concat marks (repeat nil)))]
      (if mark-width
        (do (planes/adopt! group mesh)
            (.set (.-position mesh) (+ left (* 0.5 mark-width)) y 0.02)
            (.set (.-scale mesh) mark-width 0.92 1)
            (planes/set-color! mesh (color/oklch->rgb (palette/color-of theme-name color-key)) (* strength opacity)))
        (set! (.-visible mesh) false)))))

(defn update-caret!
  "Blinks while the page has the keyboard, and rests faint otherwise."
  [layer {:keys [page-object buffer token-lines theme-name code-colors focused? since-change viewport]}]
  (if-let [[caret-x caret-y] (when (and page-object buffer (> (:text-share page-object) 0.4))
                               (caret-point (:visual page-object) buffer))]
    (let [{:keys [^js group visual pixels-per-unit opacity screen-y]} page-object
          {:keys [character-width]} (:geometry visual)
          path (:path buffer)
          blink-period 1060
          steady-after-change 500
          most-spans 400
          ;; At least a pixel and a half wide.
          caret-width (max 0.09 (/ 1.5 (max 1 pixels-per-unit)))
          ;; A caret at rest, while the keyboard is elsewhere, has this share
          ;; of its strength.
          resting-share 0.45
          caret-opacity (cond
                          (not focused?) (* resting-share opacity)
                          (or (< since-change steady-after-change)
                              (< (mod since-change blink-period) (* 0.5 blink-period))) (min 1 (* 1.2 opacity))
                          :else 0)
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
      (draw-brackets! layer page-object buffer token-lines theme-name))
    (hide-all! layer)))

(defn- screen-point [{:keys [screen-x screen-y pixels-per-unit]} [x y]]
  [(+ screen-x (* pixels-per-unit x)) (- screen-y (* pixels-per-unit y))])

(defn line-screen-point
  "nil when the page doesn't show the line, as one showing its committed text."
  [{:keys [visual] :as page-object} path line visual-column]
  (when (and visual (not (:committed? visual)))
    (some->> (local-line-point visual path line visual-column) (screen-point page-object))))

(defn caret-screen-point [{:keys [visual] :as page-object} buffer]
  (when (and visual buffer (not (:committed? visual)))
    (some->> (caret-point visual buffer) (screen-point page-object))))
