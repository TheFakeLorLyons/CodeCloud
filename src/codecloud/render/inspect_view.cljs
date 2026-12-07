(ns codecloud.render.inspect-view
  "The inspect key, Ctrl or Cmd held over readable code: finds what the
  token under the pointer lights up, previews a defined name, and draws the
  lit tokens glowing over the page's text."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.inspection :as inspection]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.shown :as shown]
            [codecloud.render.camera :as camera]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.grid :as grid]
            [codecloud.render.lru :as lru]
            [codecloud.render.page-text :as page-text]
            [codecloud.render.pages :as pages]
            [codecloud.render.planes :as planes]
            [codecloud.render.text :as text]
            ["three" :as three]))

(defn inspecting?
  "True while the inspect key is held over the cloud with the pointer
  free: not dragging, carrying, or selecting, and no menu open."
  [app]
  (let [{:keys [pointer drag carried selecting] key-held? :inspect-key?} @(:frame app)]
    (boolean (and key-held? (:inside? pointer) (nil? drag) (nil? carried) (not selecting)
                  (nil? (:menu @(:state app)))))))

;; What lights up

(defn- lexed!
  "Token lines and the bracket depth at each line's start for `source`,
  lines or a text, lexed once while the same source is drawn, for the
  few files the pointer visited last."
  [app path language-id source]
  (let [files-kept 4
        cache (or (:inspect-lexing @(:frame app))
                  (let [created (lru/create)] (swap! (:frame app) assoc :inspect-lexing created) created))
        kept (lru/recall cache path)]
    (if (and kept (identical? source (:source kept)) (= language-id (:language-id kept)))
      kept
      (let [token-lines (if (string? source)
                          (text/tokenize-source language-id source)
                          (highlight/tokenize-lines language-id source))]
        (lru/remember! cache path {:source source :language-id language-id :token-lines token-lines
                                   :depths (highlight/line-bracket-depths token-lines)}
                       files-kept)))))

(defn- file-tokens
  "{:token-lines :depths :language-id} of the file under `hit` as its page
  draws it, an edited file from its buffer, or nil while its text has not
  arrived."
  [app {:keys [id node origin]}]
  (let [state @(:state app)
        path (:path origin)
        language-id (page/file-language node path)
        source (or (get-in state [:buffers path :lines])
                   (some #(when (= path (:path %)) (:text %)) (shown/source-of state id)))]
    (when source
      (assoc (lexed! app path language-id source) :language-id language-id))))

(defn- inspection-at
  "What the inspect key lights up over `hit`, readable code, as
  {:namespace-id :path :token :lights :depths :language-id :defined?}, or
  nil off the code."
  [app {:keys [id origin page local] :as hit}]
  (when-let [{:keys [token-lines depths language-id]} (file-tokens app hit)]
    (when-let [position (editing-view/character-position page local (:path origin) token-lines)]
      (let [snapshot (:visible-snapshot @(:state app))
            defined? (fn [written] (seq (definitions/choices snapshot id written 1)))
            lights (inspection/lights token-lines position {:defined? defined?
                                                            :lisp? (:lisp? (catalog/language language-id))})]
        {:namespace-id id
         :path (:path origin)
         :token (inspection/token-at token-lines position)
         :lights lights
         :depths depths
         :token-lines token-lines
         :language-id language-id
         :defined? (boolean (some #(= :gold (:style %)) lights))}))))

(defn name-place
  "The name written under `hit`, readable code, whole as the lexer reads
  it, as {:text :path :line :column :language-id}, its line and column
  from zero, or nil off a name or while the text has not arrived."
  [app {:keys [origin page local] :as hit}]
  (when-let [{:keys [token-lines language-id]} (file-tokens app hit)]
    (when-let [position (editing-view/character-position page local (:path origin) token-lines)]
      (let [token (inspection/token-at token-lines position)]
        (when (inspection/name-token? token)
          {:text (:text token) :path (:path origin) :line (:line token) :column (:start token)
           :language-id language-id})))))

(defn- subject [inspection]
  (when inspection
    [(:namespace-id inspection) (:path inspection) (:line (:token inspection)) (:index (:token inspection))]))

(defn- asks-editor?
  "True for a name on a page the editor's language features read, whose
  hover the editor gives."
  [{:keys [token language-id]}]
  (and (inspection/name-token? token) (editor-features/reads-through-editor? language-id)))

(defn- show-inspection!
  "Keeps `current` as what the inspect key lights, and when the token under
  the pointer changes, previews a defined name at the zoom of the grid cell
  it is in, asks the editor for a hover, or closes what the pointer held."
  [app current]
  (let [previous (:inspection @(:frame app))
        dispatch! (:dispatch! app)]
    (when (not= (subject previous) (subject current))
      (swap! (:frame app) assoc :inspection current)
      (when (:editor-hover @(:state app))
        (dispatch! [:end-editor-hover]))
      (let [{:keys [x y]} (:pointer @(:frame app))]
        (if (:defined? current)
          (dispatch! [:preview-name {:namespace-id (:namespace-id current) :name (get-in current [:token :text]) :x x :y y
                                     :zoom (:zoom (grid/cell-at app x y) 1)}])
          (do (when (:defined? previous)
                (dispatch! [:end-preview]))
              (when (asks-editor? current)
                (dispatch! [:editor-hover {:path (:path current) :line (get-in current [:token :line])
                                           :column (get-in current [:token :start]) :x x :y y}]))))))))

(defn refresh!
  "Finds what the inspect key lights up under the pointer, given what the
  pointer is over, `hit`, readable code when `readable?`."
  [app hit readable?]
  (show-inspection! app (when (and readable? (inspecting? app)) (inspection-at app hit))))

(defn release!
  "Lets go of what the inspect key lit once inspecting stopped, as when a
  drag began or the key came up, closing the preview it opened."
  [app]
  (when (and (:inspection @(:frame app)) (not (inspecting? app)))
    (show-inspection! app nil)))

;; Drawing what lights up

(defn create-layer
  "Meshes drawing the lit tokens of one page again over its text, one for
  each line they cover, kept and drawn anew when what they show changes."
  []
  {:meshes (atom []) :drawn (atom nil)})

(defn- glow-mesh []
  (let [^js mesh (three/Mesh. planes/unit-plane (three/MeshBasicMaterial. #js {:transparent true :depthTest false
                                                                               :depthWrite false :opacity 0}))]
    ;; After the text tiles, which draw at 2.
    (set! (.-renderOrder mesh) 3)
    mesh))

(defn- pooled! [{:keys [meshes]} index]
  (or (get @meshes index)
      (let [mesh (glow-mesh)]
        (swap! meshes conj mesh)
        mesh)))

(defn- hide! [{:keys [meshes drawn]}]
  (doseq [^js mesh @meshes]
    (set! (.-visible mesh) false))
  (reset! drawn nil))

(defn- stronger
  "Color `hex` drawn stronger: more saturated and a step further from the
  page's lightness, a gray brightened alone. A color not written as
  #rrggbb stays."
  [hex theme-name]
  (if-not (and (string? hex) (re-matches #"#[0-9a-fA-F]{6}(?:[0-9a-fA-F]{2})?" hex))
    hex
    (let [[lightness chroma hue] (color/rgb->oklch (color/hex->rgb (subs hex 0 7)))
          gray-chroma 0.04
          gray? (< chroma gray-chroma)
          step (* (if (= :night theme-name) 1 -1) (if gray? 0.09 0.05))
          saturation 1.7
          most-chroma 0.32]
      (color/oklch->hex [(max 0 (min 1 (+ lightness step)))
                         (if gray? chroma (min most-chroma (* saturation chroma)))
                         hue]))))

(defn- token-depth
  "The bracket depth lit token `lit` stands at, from the depth at the
  start of its line."
  [token-lines depths {:keys [line index]}]
  (first (reduce (fn [[_ depth] token] (highlight/bracket-step depth token))
                 [0 (get depths line 0)]
                 (take (inc index) (get token-lines line)))))

(defn- glow-style
  "{:color :italic? :bold? :glow-color :glow :passes} drawing lit token
  `lit` in its style, :glow and its color giving its halo."
  [{:keys [token-lines depths language-id]} {:keys [kind style] :as lit} code-colors theme-name]
  (let [own (code-colors/style code-colors theme-name kind (catalog/language-family language-id))
        base (or (when (= :bracket kind) (code-colors/bracket-color code-colors theme-name (token-depth token-lines depths lit)))
                 (:color own))
        strong (stronger base theme-name)]
    (merge (select-keys own [:italic? :bold?])
           (case style
             :gold {:color (palette/hex-of theme-name :inspect-gold) :glow-color (palette/hex-of theme-name :inspect-glow)
                    :glow 0.55 :passes 2}
             :bracket {:color strong :glow-color strong :glow 0.65 :passes 3}
             :enclosing {:color strong :glow-color strong :glow 0.4 :passes 2}
             {:color strong :glow-color strong :glow 0.22 :passes 1}))))

(defn- row-runs
  "[[left y] columns runs] for each row of the page with `visual` that the
  lit tokens of `inspection` reach: where the row's lit runs start, the
  columns they span, and each run's text and style, its column counted
  from that start. A token its line wraps through lights on each row."
  [{:keys [token-lines lights path] :as inspection} {:keys [geometry files]} code-colors theme-name]
  (let [pieces (for [{:keys [line start end] :as lit} lights
                     :let [line-text (inspection/line-text token-lines line)
                           from (editing-state/visual-column line-text start page/tab-size)
                           to (editing-state/visual-column line-text end page/tab-size)
                           panel-line (page/origin-panel-line files path (inc line))]
                     :when (and panel-line (< from to))
                     :let [shown (source/expand-tabs (subs line-text start end) from)
                           style (glow-style inspection lit code-colors theme-name)]
                     {:keys [row offset] piece-from :from piece-to :to} (page/row-pieces geometry panel-line from to)]
                 (assoc style
                        :row row
                        :offset offset
                        :length (- piece-to piece-from)
                        :text (subs shown (- piece-from from) (- piece-to from))))]
    (for [[row pieces-on-row] (sort-by key (group-by :row pieces))
          :let [row-start (reduce min (map :offset pieces-on-row))
                row-end (reduce max (map #(+ (:offset %) (:length %)) pieces-on-row))
                [x y] (page/row-center geometry row)]]
      [[(+ x (* (:character-width geometry) row-start)) y]
       (- row-end row-start)
       (map #(assoc % :column (- (:offset %) row-start)) pieces-on-row)])))

(defn- draw-lit!
  "Draws the lit tokens of `inspection` over the text of `page-object` at
  `level` canvas pixels per line, one mesh for each row."
  [layer {:keys [visual ^js overlay]} inspection level theme-name code-colors editor-font]
  (let [{:keys [character-width]} (:geometry visual)
        ;; Room for the halo around the glyphs, in characters and lines.
        margin 1.5
        margin-lines 0.6
        drawn-rows (row-runs inspection visual code-colors theme-name)]
    (doseq [[index [[left y] columns runs]] (map-indexed vector drawn-rows)]
      (let [^js mesh (pooled! layer index)
            ^js material (.-material mesh)
            {:keys [texture]} (text/glow-texture editor-font level {:columns columns :margin margin :margin-lines margin-lines} runs)]
        (when-let [^js previous (.-map material)] (.dispose previous))
        (set! (.-map material) texture)
        (set! (.-needsUpdate material) true)
        (when-not (identical? overlay (.-parent mesh))
          (when-let [^js parent (.-parent mesh)] (.remove parent mesh))
          (.add overlay mesh))
        (.set (.-position mesh) (+ left (* 0.5 columns character-width)) y 0.001)
        (.set (.-scale mesh) (* character-width (+ columns (* 2 margin))) (+ 1 (* 2 margin-lines)) 1)))
    (doseq [^js mesh (drop (count drawn-rows) @(:meshes layer))]
      (set! (.-visible mesh) false))
    (count drawn-rows)))

(defn update!
  "Draws what the inspect key lights up over the text of its page, anew
  when what it shows or how sharply changes, and fades it with the text."
  [layer app theme-name]
  (let [{:keys [inspection]} @(:frame app)
        page-object (when inspection (pages/page-of (:page-layer app) (:namespace-id inspection)))
        text-showing 0.4]
    (if-not (and page-object (> (:text-share page-object 0) text-showing) (seq (:lights inspection)))
      (when @(:drawn layer) (hide! layer))
      (let [state @(:state app)
            editor-font (camera/editor-font state)
            code-colors (display-settings/shown-code-colors state)
            level (page-text/tile-level (:pixels-per-unit page-object) (.getPixelRatio ^js (:renderer app)))
            drawn-key [(subject inspection) (:lights inspection) level theme-name code-colors editor-font
                       (get-in page-object [:visual :geometry])]
            line-count (if (= drawn-key (:key @(:drawn layer)))
                         (:line-count @(:drawn layer))
                         (let [drawn (draw-lit! layer page-object inspection level theme-name code-colors editor-font)]
                           (reset! (:drawn layer) {:key drawn-key :line-count drawn})
                           drawn))
            opacity (* (:text-share page-object) (min 1 (* 1.15 (:opacity page-object 1))))]
        (doseq [^js mesh (take line-count @(:meshes layer))]
          (set! (.-opacity ^js (.-material mesh)) opacity)
          (set! (.-visible mesh) (> opacity 0.003)))))))
