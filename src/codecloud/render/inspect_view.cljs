(ns codecloud.render.inspect-view
  "The inspect key, Ctrl or Cmd held over code: lights up what is under the
  pointer and previews names."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.inspection :as inspection]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.shown :as shown]
            [codecloud.render.camera :as camera]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.lru :as lru]
            [codecloud.render.page-text :as page-text]
            [codecloud.render.pages :as pages]
            [codecloud.render.planes :as planes]
            [codecloud.render.text :as text]
            ["three" :as three]))

(defn inspecting?
  "Not while dragging, selecting, or in a menu."
  [app]
  (let [{:keys [pointer drag carried selecting] key-held? :inspect-key?} @(:frame app)]
    (boolean (and key-held? (:inside? pointer) (nil? drag) (nil? carried) (not selecting)
                  (nil? (:menu @(:state app)))))))

;; What lights up

(defn- lexed!
  "Keeps the few files last pointed at."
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
  "{:token-lines :depths :language-id}, or nil before the text arrives. A
  slide's hit has the :lines and :language-id it is on."
  [app {:keys [id node origin lines] :as hit}]
  (let [state @(:state app)
        path (:path origin)
        language-id (or (:language-id hit) (page/file-language node path))
        source (or lines
                   (get-in state [:buffers path :lines])
                   (some #(when (= path (:path %)) (:text %)) (file-texts/source-of state id)))]
    (when source
      (assoc (lexed! app path language-id source) :language-id language-id))))

(defn- inspection-at
  "{:page-id :proposed? :namespace-id :path :zoom :token :name :lights
  :depths :language-id}, or nil."
  [app {:keys [id origin page local proposed? zoom] :or {zoom 1} :as hit}]
  (when-let [{:keys [token-lines depths language-id]} (file-tokens app hit)]
    (when-let [position (editing-view/character-position page local (:path origin) token-lines)]
      (let [namespace-id (:namespace-id hit id)
            snapshot (shown/name-snapshot @(:state app))
            named (inspection/name-at token-lines position language-id)
            defined? (fn [written] (seq (definitions/choices snapshot namespace-id written 1)))]
        {:page-id id
         :proposed? proposed?
         :namespace-id namespace-id
         :path (:path origin)
         :zoom zoom
         :token (or named (inspection/token-at token-lines position))
         :name (:name named)
         :lights (inspection/lights token-lines position {:defined? defined? :language-id language-id})
         :depths depths
         :token-lines token-lines
         :language-id language-id}))))

(defn name-place
  "{:name :path :line :column :language-id}, zero-based, for a click. Only
  the :name of a word that the lexer doesn't mark as one, or in lines that
  are only proposed, which the editor doesn't have. nil without either."
  [app {:keys [origin page local proposed?] :as hit}]
  (when-let [{:keys [token-lines language-id]} (file-tokens app hit)]
    (when-let [position (editing-view/character-position page local (:path origin) token-lines)]
      (let [{written :name :keys [line start]} (inspection/name-at token-lines position language-id)]
        (cond
          (and written proposed?) {:name written :language-id language-id}
          written {:name written :path (:path origin) :line line :column start :language-id language-id}
          :else (when-let [word (inspection/word-at token-lines position language-id)]
                  {:name word}))))))

(defn- subject [inspection]
  (when inspection
    (let [{:keys [line start]} (:token inspection)]
      [(:page-id inspection) (:proposed? inspection) (:path inspection) line start])))

(defn- show-inspection!
  "Asks for a preview when the token changed."
  [app current]
  (let [previous (:inspection @(:frame app))
        dispatch! (:dispatch! app)]
    (when (not= (subject previous) (subject current))
      (swap! (:frame app) assoc :inspection current)
      (let [{:keys [x y]} (:pointer @(:frame app))]
        (cond
          (:name current) (dispatch! [:preview-name (assoc (select-keys current [:namespace-id :name :path :language-id])
                                                           :line (when-not (:proposed? current) (get-in current [:token :line]))
                                                           :column (get-in current [:token :start])
                                                           :x x :y y
                                                           :zoom (:zoom current))])
          (:name previous) (dispatch! [:end-preview]))))))

(defn refresh!
  "`readable?` when `hit` is on readable code."
  [app hit readable?]
  (show-inspection! app (when (and readable? (inspecting? app)) (inspection-at app hit))))

(defn release!
  "Also closes the preview."
  [app]
  (when (and (:inspection @(:frame app)) (not (inspecting? app)))
    (show-inspection! app nil)))

;; Drawing what lights up

(defn create-layer
  "One mesh for each row the lit tokens cover."
  []
  {:meshes (atom []) :drawn (atom nil)})

(defn- glow-mesh []
  (let [^js mesh (three/Mesh. planes/unit-plane (three/MeshBasicMaterial. #js {:transparent true
                                                                               :depthWrite false :opacity 0}))]
    ;; After the text tiles, which draw at 2.
    (set! (.-renderOrder mesh) 3)
    mesh))

(defn- hide! [{:keys [meshes drawn]}]
  (doseq [^js mesh @meshes]
    (set! (.-visible mesh) false))
  (reset! drawn nil))

(defn- stronger
  "More saturated, and further from the page's lightness. Grays only brighten."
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

(defn- token-depth [token-lines depths {:keys [line index]}]
  (first (reduce (fn [[_ depth] token] (highlight/bracket-step depth token))
                 [0 (get depths line 0)]
                 (take (inc index) (get token-lines line)))))

(defn- glow-style
  "{:color :italic? :bold? :glow-color :glow :passes}."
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
  "[[[left y] columns runs]] for each row the lit tokens reach. A run's
  column counts from the row's first."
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
  "`level` is canvas pixels per line."
  [layer {:keys [visual ^js overlay]} inspection level theme-name code-colors editor-font]
  (let [{:keys [character-width]} (:geometry visual)
        ;; Room for the halo, in characters and lines.
        margin 1.5
        margin-lines 0.6
        drawn-rows (row-runs inspection visual code-colors theme-name)]
    (doseq [[index [[left y] columns runs]] (map-indexed vector drawn-rows)]
      (let [^js mesh (planes/pooled-mesh! (:meshes layer) index glow-mesh)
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

(defn update! [layer app theme-name]
  (let [{:keys [inspection]} @(:frame app)
        page-object (when inspection
                      (pages/page-with-lines (:page-layer app) (:page-id inspection) (:proposed? inspection)))
        text-showing 0.4]
    (if-not (and page-object (> (:text-share page-object 0) text-showing) (seq (:lights inspection)))
      (when @(:drawn layer) (hide! layer))
      (let [state @(:state app)
            editor-font (camera/editor-font state)
            code-colors (display-settings/shown-code-colors state)
            level (page-text/tile-level (:pixels-per-unit page-object) {:device-pixel-ratio (.getPixelRatio ^js (:renderer app))})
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
