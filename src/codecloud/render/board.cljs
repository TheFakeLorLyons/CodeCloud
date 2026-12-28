(ns codecloud.render.board
  "The whiteboard, in the cloud's place during a tour. It has a camera and
  pages of its own, made for the first tour, so the cloud stays as it was.
  The stylesheet says where everything on it goes."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.proposal :as proposal]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.slide :as slide]
            [codecloud.presentation.slide-code :as slide-code]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.render.camera :as camera]
            [codecloud.render.cloud-on-slide :as cloud-on-slide]
            [codecloud.render.dom :as dom]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.icons :as icons]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            ["three" :as three]))

(defn create-board [^js renderer]
  {:own (delay (let [near-plane 0.5
                     far-plane 100000
                     scene (three/Scene.)]
                 {:scene scene
                  :camera (three/PerspectiveCamera. navigation/field-of-view 1 near-plane far-plane)
                  :page-layer (pages/create-layer scene renderer)}))
   ;; :come is how far the board has come, from 0 to 1, :given the state it
   ;; shows, kept while it leaves, :built what `built-slide` keeps, and
   ;; :drawn-places the `places` of the last frame. By `code-shown`,
   ;; :scrolls has how far the code is scrolled, in pixels, and :held where
   ;; it stood when typing in it began.
   :shown (atom {:come 0})})

(defn on-board
  "`app` with the board's scene, camera, and pages in place of the cloud's."
  [{:keys [board] :as app}]
  (merge app @(:own board)))

(defn draw-again!
  "For a graphics card that lost everything."
  [{:keys [board]}]
  (when (realized? (:own board))
    (pages/draw-again! (:page-layer @(:own board)))))

;; Coming and leaving

(defn advance!
  "The board comes in from the left, where it stands beside the cloud, and
  leaves the same way. Returns how far it has come, from 0 to 1."
  [{:keys [board hud] :as app} {:keys [elapsed motion]}]
  (let [state @(:state app)
        touring? (tour-state/touring? state)
        seconds-to-come 0.35
        step (if (zero? motion) 1 (/ elapsed seconds-to-come))
        before (:come @(:shown board))
        come (if touring? (min 1 (+ before step)) (max 0 (- before step)))]
    (when touring?
      (swap! (:shown board) assoc :given state))
    (when (not= come before)
      (let [^js root (dom/find-in (:root hud) ".hud-board")
            away (js/Math.pow (- 1 come) 3)]
        (swap! (:shown board) assoc :come come)
        (dom/toggle-class! root "is-open" (pos? come))
        (set! (.. root -style -transform) (if (zero? away) "" (str "translateX(" (* -100 away) "%)")))))
    (when (and (zero? come) (pos? before))
      (reset! (:shown board) {:come 0})
      (pages/sync-pages! (:page-layer (on-board app)) {}))
    come))

(defn covers-cloud?
  "The board stands in its place, and the slide shows nothing of it."
  [{:keys [board state] :as app}]
  (and (= 1 (:come @(:shown board))) (tour-state/touring? @state) (not (cloud-on-slide/shows? app))))

;; What shows

(defn- in-sight? [{:keys [top height]} view]
  (and (< top (+ (:top view) (:height view))) (> (+ top height) (:top view))))

(defn- shown-slides
  "[{:slide :area :clip}]: the slide the tour is at, or on slide 0 those
  whose pictures are in sight."
  [{:keys [hud]} {:keys [tour]}]
  (let [^js root (:root hud)
        code-half (dom/box-of (dom/find-in root ".board-code"))
        overview (dom/box-of (dom/find-in root ".overview-slides"))]
    (cond
      code-half [{:slide (:slide tour) :area code-half :clip code-half}]
      overview (for [^js picture (array-seq (.querySelectorAll root ".slide-picture"))
                     :let [area (dom/box-of picture)]
                     :when (and area (in-sight? area overview))]
                 {:slide (js/parseInt (.. picture -dataset -slide)) :area area :clip overview}))))

(defn- places
  "Where the code and the view of the cloud stand, which the stylesheet and
  scrolling can change without the state."
  [{:keys [board] :as app} state]
  [(shown-slides app state) (cloud-on-slide/place app) (:scrolls @(:shown board))])

(defn moving? [{:keys [board] :as app}]
  (let [{:keys [come behind? given drawn-places]} @(:shown board)]
    (or behind? (< 0 come 1) (and (= 1 come) (not= drawn-places (places app given))))))

(defn- code-shown
  "What code the slide at hand shows: its own, or a definition looked up."
  [{{:keys [path slide asides]} :tour}]
  [path slide asides])

(defn- slide-limits
  "How large a slide's code may be, and how much of it to show. Once it is
  typed in, it stays as large as it was, and where it was while it can."
  [{:keys [board] :as app} {:keys [area]} {:keys [tour] :as state}]
  (if (pos? (:slide tour))
    (let [{:keys [pixels left top code-characters] held-area :area} (get-in @(:shown board) [:held (code-shown state)])
          held? (and (seq (:kept-parts tour)) (= area held-area))
          limits (if held?
                   {:least pixels :most pixels :left left :top top}
                   (slide/line-limits (camera/reading-pixels app)))]
      {:limits limits
       :held? held?
       :wrap-width (cond-> (slide/wrap-width area limits (:character-width @(:frame app)))
                     held? (max code-characters))})
    {:limits {:least 1 :most 11} :wrap-width 60 :most-lines 10}))

(defn- slide-inputs
  "What a slide's pages are made of. Only the texts of its own files, so
  that a caret that moves changes none of it, nor do words on its card."
  [{:keys [tour buffers dirty-paths] :as state} {:keys [title] :as card} shape]
  (let [{:keys [answers made trying asides kept-parts proposed]} tour
        paths (distinct (concat (tour/files-named [card]) (map :file asides)))]
    ;; As text, since a keyword sent again is another one.
    (-> [card (str (get-in answers [title :picked])) (get made title) trying asides kept-parts (:piece proposed) (:parts proposed)]
        (into shape)
        (into (map state) [:working-snapshot :sources :editor-answers :page-colors])
        (into (mapcat (fn [path] [(get-in buffers [path :lines]) (contains? dirty-paths path)])) paths))))

(defn- tokenizer
  "For slide/pages. Reads only what changed, `lexing` holding what was read
  before."
  [app {:keys [buffers]} lexing]
  (fn [{:keys [path language side-now]} side lines line-count]
    (let [typed (when (= side (or side-now :new)) (get-in buffers [path :lines]))]
      (if typed
        (editing-view/buffer-tokens app path language typed)
        (editing-view/relexed! lexing [path side] language (subvec lines 0 line-count))))))

(defn- look-finder
  "For slide/pages. `looks` holds those found before."
  [looks]
  (fn [{:keys [working-snapshot page-colors dirty-paths] :as state} {:keys [path] :as piece} character-width]
    (let [inputs [working-snapshot page-colors (contains? dirty-paths path) character-width]
          kept (get @looks path)]
      (if (collections/same-values? inputs (:inputs kept))
        (:look kept)
        (let [look (slide/look-of state piece character-width)]
          (swap! looks assoc path {:inputs inputs :look look})
          look)))))

(defn- built-slide
  "{:pages :pieces :number}, the one kept while what it comes from is the
  same, or once the frame has no more time."
  [{:keys [board] :as app} state {:keys [slide]} {:keys [wrap-width most-lines]} time-left?]
  (let [character-width (:character-width @(:frame app))
        card (get-in state [:tour :cards (dec slide)])
        inputs (slide-inputs state card [wrap-width character-width most-lines])
        kept (get-in @(:shown board) [:built slide])]
    (if (or (collections/same-values? inputs (:inputs kept))
            (not (time-left?)))
      kept
      (let [pieces (cond-> (slide-code/pieces state card) most-lines (slide/shortened most-lines))
            {:keys [lexing looks] :as remembered} (or (:remembered kept) {:lexing (atom {}) :looks (atom {})})]
        (merge {:inputs inputs :pieces pieces :remembered remembered}
               (if (and (some :waiting-for pieces) (= card (first (:inputs kept))))
                 ;; The text comes again after the cloud reads a changed
                 ;; file, and the slide stays as it was until then.
                 (select-keys kept [:pages :number])
                 {:pages (vec (slide/pages state slide pieces wrap-width character-width
                                           :tokenize (if most-lines slide/tokenized (tokenizer app state lexing))
                                           :look (look-finder looks)))
                  :number (:builds (swap! (:shown board) update :builds (fnil inc 0)))}))))))

(defn piece-of
  "The piece of the slide that the page with `id` shows, as slide-code/pieces has
  it."
  [{:keys [board]} [slide :as id]]
  (some #(when (= id (:id %)) (:piece %)) (get-in @(:shown board) [:built slide :pages])))

(defn- built-slides
  "{slide built}, as many as a frame has time for."
  [{:keys [board] :as app} state shown]
  (let [started (js/performance.now)
        build-milliseconds 10
        time-left? #(< (- (js/performance.now) started) build-milliseconds)
        built (into {}
                    (keep (fn [{:keys [slide] :as place}]
                            (when-let [found (built-slide app state place (slide-limits app place state) time-left?)]
                              [slide found])))
                    shown)]
    (swap! (:shown board) assoc :built built :behind? (not (time-left?)))
    built))

;; Drawing

(defn- aim-camera! [app]
  (let [{:keys [^js camera]} (on-board app)
        {:keys [width height]} (camera/viewport app)
        aspect (/ width height)]
    (when (not= aspect (.-aspect camera))
      (set! (.-aspect camera) aspect)
      (.updateProjectionMatrix camera))
    (.updateMatrixWorld camera)))

(defn- caret-pixels
  "How far down the screen the caret is, or nil when the slide doesn't have
  it."
  [{:keys [editing] :as state} slide-pages {:keys [pixels centers]}]
  (when-let [buffer (shown/edited-buffer state)]
    (let [edited-id (slide/edited-page-id state)]
      (some (fn [[{:keys [id visual]} [_ center-y]]]
              (when (= id edited-id)
                (when-let [[_ local-y] (editing-view/caret-point (if (:proposed? editing) (:proposed visual) visual) buffer)]
                  (- center-y (* pixels local-y)))))
            (map vector slide-pages centers)))))

(defn- fitted-slide
  "As slide/fitted has it, scrolled to the caret once that has moved."
  [{:keys [board frame] :as app} {:keys [editing] :as state} {:keys [area] :as place} slide-pages screen-pixel]
  (let [{:keys [scrolls caret caret-seen-at]} @(:shown board)
        {:keys [caret-changed-at selecting]} @frame
        geometries (map (comp :geometry :visual) slide-pages)
        shown-code (code-shown state)
        {:keys [held?] first-limits :limits} (slide-limits app place state)
        fit (fn [limits scroll] (slide/fitted geometries area limits scroll screen-pixel))
        caret-y #(caret-pixels state slide-pages %)
        fitted (fit first-limits (get scrolls shown-code 0))
        ;; Typing in an open change picks it, and its old lines go. The
        ;; line typed in stays where it was, as far as it can.
        open? (proposal/open? state)
        old-lines-gone? (and held? (:open? caret) (not open?) (= (:path caret) (:path editing)))
        risen (if old-lines-gone? (- (:y caret) (or (caret-y fitted) (:y caret))) 0)
        limits (cond-> first-limits old-lines-gone? (update :top + risen))
        steady (if old-lines-gone? (fit limits (- (:scroll fitted) risen)) fitted)
        steady-y (caret-y steady)
        ;; Under the pointer code stays where it is, unless the caret leaves
        ;; the board. The first and last lines fade out.
        lines-around (if selecting 0.5 4)
        scroll (if (and steady-y (or (not held?) (not= caret-changed-at caret-seen-at)))
                 (slide/scroll-to-show steady area steady-y lines-around)
                 (:scroll steady))
        placed (if (= scroll (:scroll steady)) steady (fit limits scroll))
        held (if held?
               {:top (:top limits)}
               (assoc (select-keys placed [:pixels :left :top])
                      :area area
                      :code-characters (reduce max 0 (map :code-characters geometries))))]
    (swap! (:shown board) #(cond-> (-> %
                                       (assoc-in [:scrolls shown-code] scroll)
                                       (update-in [:held shown-code] merge held)
                                       (assoc :caret (when steady-y {:path (:path editing) :open? open? :y (caret-y placed)})))
                             steady-y (assoc :caret-seen-at caret-changed-at)))
    placed))

(defn- name-end
  "Where on screen the band with a page's file name ends, half way down."
  [{:keys [width height] :as geometry} [center-x center-y] pixels]
  [(+ center-x (* 0.5 pixels width))
   (- center-y (* 0.5 pixels (+ (* 0.5 height) (page/code-top geometry))))])

(defn- placed-pages
  "[{:id :visual :rows :source-key :pinned :name-end}], with how far the
  slide shown on its own scrolls."
  [app board-app state shown built]
  (vec (for [{:keys [slide area clip] :as place} shown
             :let [{:keys [number] slide-pages :pages} (get built slide)]
             :when (seq slide-pages)
             :let [screen-pixel (/ 1 (.getPixelRatio ^js (:renderer app)))
                   {:keys [pixels centers scroll most-scroll]}
                   (if (pos? (get-in state [:tour :slide]))
                     (fitted-slide app state place slide-pages screen-pixel)
                     (slide/fitted (map (comp :geometry :visual) slide-pages) area
                                   (:limits (slide-limits app place state)) 0 screen-pixel))]
             [{:keys [id visual] :as slide-page} center] (map vector slide-pages centers)]
         (assoc slide-page
                :source-key [number id]
                :scroll scroll
                :most-scroll most-scroll
                :name-end (name-end (:geometry visual) center pixels)
                :pinned {:center (camera/point-at-pixels board-app center pixels) :clip clip}))))

(defn- notes-of [pieces]
  (string/join " " (keep :note pieces)))

(defn- show-around-code!
  "What the slide couldn't find, and that more code is above or below."
  [{:keys [hud]} pieces {:keys [scroll most-scroll] :or {scroll 0 most-scroll 0}}]
  (let [^js half (dom/find-in (:root hud) ".board-code")
        note (dom/find-in half ".board-note")]
    (dom/set-text! note (notes-of pieces))
    (dom/toggle-class! note "is-below" (some :goes-on? pieces))
    (dom/toggle-class! (.-parentElement half) "has-misfit" (some :misfit? pieces))
    (dom/toggle-class! half "has-more-above" (pos? scroll))
    (dom/toggle-class! half "has-more-below" (< scroll most-scroll))))

(defn- show-file-buttons!
  "One at the name of each file the cloud has, which goes there."
  [{:keys [board hud dispatch!]} {:keys [left top]} placed]
  (let [^js holder (dom/find-in (:root hud) ".slide-files")
        in-cloud (filter #(get-in % [:piece :namespace-id]) placed)
        locations (mapv (fn [{:keys [piece visual]}]
                          (assoc (select-keys (page/panel-line-origin (:files visual) 0) [:path :line])
                                 :namespace-id (:namespace-id piece)))
                        in-cloud)]
    (dom/on-change! (:shown board) :file-buttons locations
                    #(dom/replace-children! holder
                                            (for [{:keys [path] :as location} locations]
                                              [:button.slide-file {:type "button" :title "Go to it in the cloud"
                                                                   :aria-label (str "Go to " path " in the cloud")
                                                                   ;; The code below would take the press.
                                                                   :on-pointerdown (fn [^js event] (.stopPropagation event))
                                                                   :on-click (fn [_] (dispatch! [:go-to-code location]))}
                                               icons/cloud])))
    (doseq [[^js button [x y]] (map vector (array-seq (.-children holder)) (map :name-end in-cloud))]
      (set! (.. button -style -transform) (dom/translation (- x left) (- y top))))))

(defn- show-notes-on-pictures!
  "On those without code to show."
  [{:keys [hud]} built]
  (doseq [[slide {:keys [pages pieces]}] built]
    (some-> (dom/find-in (:root hud) (str ".slide-picture[data-slide=\"" slide "\"]"))
            (dom/set-text! (if (seq pages) "" (notes-of pieces))))))

(defn update!
  "Lays out what shows and builds its pages. `look` is what every page is
  drawn with, as for the cloud's."
  [{:keys [board] :as app} look]
  (aim-camera! app)
  (let [state (:given @(:shown board))
        {:keys [page-layer camera] :as board-app} (on-board app)
        {:keys [forward right up]} (camera/basis board-app)
        shown (shown-slides app state)
        built (built-slides app state shown)
        placed (placed-pages app board-app state shown built)
        by-id (into {} (map (juxt :id identity)) placed)
        code-place [(:scroll (first placed)) (map :source-key placed)]]
    (if (pos? (get-in state [:tour :slide]))
      (do (show-around-code! app (:pieces (get built (get-in state [:tour :slide]))) (first placed))
          (show-file-buttons! app (:area (first shown)) placed))
      (show-notes-on-pictures! app built))
    (when (not= code-place (:code-place @(:shown board)))
      ;; Other code may be under the pointer now.
      (swap! (:frame app) assoc-in [:pointer :moved?] true))
    (swap! (:shown board) assoc :clip (:clip (first shown)) :most-scroll (:most-scroll (first placed)) :code-place code-place
           :drawn-places (places app state))
    (pages/sync-pages! page-layer (update-vals by-id :visual))
    (pages/update-pages! page-layer
                         (merge look
                                {:still? true
                                 :display-mode :code
                                 :camera camera
                                 :forward forward
                                 :right right
                                 :up up
                                 :positions {}
                                 :offset-of (constantly [0 0 0])
                                 :source-of (fn [id] (when-let [{:keys [source-key rows]} (get by-id id)]
                                                       {:source-key source-key :lines rows}))
                                 :source-key-of (comp :source-key by-id)
                                 :pinned (update-vals by-id :pinned)}))
    (when-let [waiting-for (seq (keep :waiting-for (mapcat :pieces (vals built))))]
      ((:dispatch! app) [:need-tour-sources waiting-for]))))

(defn scroll! [{:keys [board] :as app} pixels]
  (let [{:keys [most-scroll]} @(:shown board)]
    (swap! (:shown board) update-in [:scrolls (code-shown @(:state app))]
           #(max 0 (min (or most-scroll 0) (+ (or % 0) pixels))))))

(defn scroll-screens!
  "Nearly whole ones, so a few lines stay to read on from."
  [{:keys [hud] :as app} screens]
  (when-let [{:keys [height]} (dom/box-of (dom/find-in (:root hud) ".board-code"))]
    (scroll! app (* 0.85 height screens))))

(defn surroundings
  "[{:left :top :width :height}] of the screen that the board leaves free."
  [{:keys [hud] :as app}]
  (let [{:keys [width height]} (camera/viewport app)
        {:keys [left top] surface-width :width surface-height :height} (dom/box-of (dom/find-in (:root hud) ".board-surface"))
        right (+ left surface-width)
        bottom (+ top surface-height)]
    [{:left 0 :top 0 :width width :height top}
     {:left 0 :top bottom :width width :height (- height bottom)}
     {:left 0 :top top :width left :height surface-height}
     {:left right :top top :width (- width right) :height surface-height}]))

(defn render!
  "Over what is drawn already."
  [{:keys [board hud] :as app}]
  (let [^js renderer (:renderer app)
        {:keys [^js camera page-layer] board-scene :scene} (on-board app)
        viewport-height (camera/viewport-height app)
        clip-to! (fn [{:keys [left top width height]}]
                   (.setScissor renderer left (- viewport-height top height) width height))]
    (when-let [surface (dom/box-of (dom/find-in (:root hud) ".board-surface"))]
      (.setScissorTest renderer true)
      (clip-to! surface)
      (.setClearColor renderer (three/Color. (palette/hex-of (:theme-key @(:frame app)) :board)) 1)
      (.clear renderer)
      (when-let [clip (:clip @(:shown board))]
        (pages/draw-bodies! page-layer [])
        (clip-to! clip)
        (.render renderer board-scene camera))
      (.setScissorTest renderer false)
      (.setClearColor renderer 0x000000 1))))
