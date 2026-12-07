(ns codecloud.render.grid
  "The grid pinning up to four cells to the screen, like VS Code's editor
  groups. Each cell has a header of tabs and a body where pages draw clipped
  at the cell's zoom, windows show through, and sessions stand."
  (:require ["three" :as three]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]
            [codecloud.render.pages :as pages]
            [codecloud.render.zoom-control :as zoom-control]))

(def ^:private header-pixels
  "Height of a cell's header, above its body."
  32)

(def ^:private cell-gap
  "Pixels between cells."
  10)

(defn create-grid
  "The overlay holding the cells' frames and headers and the borders
  between them, put first in the HUD's `root` so the panes and menus stay
  above it."
  [^js hud-root dispatch]
  (let [^js root (dom/element [:div.hud-grid])]
    (.insertBefore hud-root root (.-firstChild hud-root))
    {:root root
     :dispatch dispatch
     :frames (atom [])
     :header-keys (atom [])
     :shown-places (atom nil)
     :placed-cells (atom [])
     :placed-area (atom nil)
     :splits (atom windows-state/even-splits)
     :wheel (atom {:gathered 0 :at 0})}))

;; Where the cells fall

(defn- title-bottom
  "Where the title in the top left ends, as the title publishes it."
  []
  (let [published (.getPropertyValue (.-style (.-documentElement js/document)) "--title-bottom")
        parsed (js/parseFloat published)]
    (if (js/isNaN parsed) 64 parsed)))

(defn- available-area
  "The part of the view the grid fills, left of the dock and, unless the
  bars along the edges hide themselves, below the title and above the
  timeline."
  [app {:keys [auto-hide-bars?]}]
  (let [{:keys [height]} (camera/viewport app)
        margin 16
        least-top 64
        timeline-pixels 84
        top (if auto-hide-bars? margin (max least-top (+ (title-bottom) 8)))
        bottom (if auto-hide-bars? (- height margin) (- height timeline-pixels))
        right (- (camera/open-width app) margin)]
    {:left margin :top top :width (max 120 (- right margin)) :height (max 120 (- bottom top))}))

(defn- body-of [{:keys [left top width height]}]
  {:left left :top (+ top header-pixels) :width width :height (max 1 (- height header-pixels))})

(defn- inside? [{:keys [left top width height]} x y]
  (and (<= left x (+ left width)) (<= top y (+ top height))))

(defn cells
  "The cells shown this frame, each {:index :cell :item :rect :body :layer
  :zoom :element}, :item the shown tab and :element the body's element."
  [app]
  (:grid-cells @(:frame app)))

(defn cell-at
  "The cell under screen point [x y], or nil."
  [app x y]
  (some #(when (inside? (:rect %) x y) %) (cells app)))

(defn covers?
  "True when the shown grid covers screen point [x y], gaps included."
  [app x y]
  (boolean (when-let [grid-area (:grid-area @(:frame app))]
             (and (seq (cells app)) (inside? grid-area x y)))))

(defn- cell-showing [app kind id]
  (some #(when (and (= kind (get-in % [:item :kind])) (= id (get-in % [:item :id]))) %) (cells app)))

(defn cell-of-page
  "The cell showing page `namespace-id`, or nil, a page on a tab not shown
  being in the cloud."
  [app namespace-id]
  (cell-showing app :page namespace-id))

(defn cell-of-window [app window-id]
  (cell-showing app :window window-id))

(defn session-bodies
  "The body element of each cell showing a REPL or shell session, by the
  session's tab, with the cell's zoom, {tab {:element :zoom}}."
  [app]
  (into {}
        (keep (fn [{:keys [item element zoom]}]
                (when (= :repl (:kind item)) [(:id item) {:element element :zoom zoom}])))
        (cells app)))

;; The cells' headers

(defn item-title
  "What a tab of the grid shows as its name: a page's, a window's, or a
  session's."
  [state {:keys [kind id]}]
  (case kind
    :page (if-let [node (get-in state [:visible-snapshot :namespaces id])]
            (:leaf (scene/label-parts node))
            id)
    :window (windows-state/window-title (windows-state/window-of state id))
    :repl (repl-state/tab-label (repl-state/session state id))
    (str id)))

(defn- item-icon [state {:keys [kind id]}]
  (case kind
    :page icons/document
    :window (case (:kind (windows-state/window-of state id))
              :web icons/web
              :image icons/image
              icons/document)
    icons/repl))

(defn- place-style [{:keys [left top width height]}]
  {:left (str left "px") :top (str top "px") :width (str width "px") :height (str height "px")})

(defn- place! [^js element place]
  (doseq [[style-key style-value] (place-style place)]
    (.setProperty (.-style element) (name style-key) style-value)))

(defn- mark-drop-target!
  "Marks the frame at `target-index` as where a carried tab or cell lands,
  unless it is the frame at `source-index`."
  [frames source-index target-index]
  (doseq [[frame-index {:keys [section]}] (map-indexed vector frames)]
    (dom/toggle-class! section "is-drop-target" (and (= frame-index target-index) (not= frame-index source-index)))))

(defn- start-cell-drag!
  "Carries the cell at `index` by its header over the others, marking the
  cell under the pointer, and trades their places when the pointer rises
  there. A press that hardly moves is no drag."
  [{:keys [dispatch frames placed-cells]} index ^js event]
  (when (and (zero? (.-button event)) (not (.closest (.-target event) "button, input, .grid-tab, .zoom-control")))
    (let [start [(.-clientX event) (.-clientY event)]
          least-pixels 4
          target (atom nil)
          ^js section (:section (get @frames index))]
      (dom/toggle-class! section "is-carried" true)
      (dom/follow-drag! event
                        (fn [dx dy]
                          (when (> (js/Math.hypot dx dy) least-pixels)
                            (let [[x y] (mapv + start [dx dy])]
                              (reset! target (some #(when (inside? (:rect %) x y) (:index %)) @placed-cells))
                              (mark-drop-target! @frames index @target))))
                        (fn []
                          (mark-drop-target! @frames index nil)
                          (dom/toggle-class! section "is-carried" false)
                          (when (some? @target)
                            (dispatch [:move-cell index @target])))))))

(defn- start-tab-drag!
  "Carries a tab to another cell once the pointer moves a few pixels,
  capturing the pointer from then on, and moves it there on release. A press
  that hardly moves stays a click."
  [{:keys [dispatch frames placed-cells]} cell-index tab-index ^js event]
  (when (and (zero? (.-button event)) (not (.closest (.-target event) ".grid-tab-close")))
    (let [^js tab (.-currentTarget event)
          start-x (.-clientX event)
          start-y (.-clientY event)
          least-pixels 4
          carrying? (atom false)
          target (atom nil)
          on-move (fn [^js move-event]
                    (let [x (.-clientX move-event)
                          y (.-clientY move-event)]
                      (when (and (not @carrying?) (> (js/Math.hypot (- x start-x) (- y start-y)) least-pixels))
                        (reset! carrying? true)
                        (.setPointerCapture tab (.-pointerId move-event))
                        (dom/toggle-class! tab "is-carried" true))
                      (when @carrying?
                        (reset! target (some #(when (inside? (:rect %) x y) (:index %)) @placed-cells))
                        (mark-drop-target! @frames cell-index @target))))
          stop! (fn stop! [_]
                  (.removeEventListener tab "pointermove" on-move)
                  (.removeEventListener tab "pointerup" stop!)
                  (.removeEventListener tab "pointercancel" stop!)
                  (when @carrying?
                    (mark-drop-target! @frames cell-index nil)
                    (dom/toggle-class! tab "is-carried" false)
                    (when (and (some? @target) (not= cell-index @target))
                      (dispatch [:move-grid-tab cell-index tab-index @target]))))]
      (.addEventListener tab "pointermove" on-move)
      (.addEventListener tab "pointerup" stop!)
      (.addEventListener tab "pointercancel" stop!))))

(defn- tab-element
  "A tab of the cell at `cell-index`: a button showing it, and one taking
  it out of the grid. A right-click offers the tab's menu."
  [{:keys [dispatch] :as grid} state cell-index tab-index active? item]
  (let [title (item-title state item)
        session? (= :repl (:kind item))]
    [:div.grid-tab {:class [(str "is-" (name (:kind item))) (when active? "is-active")]
                    :role "tab"
                    :aria-selected (str active?)
                    :title title
                    :on-pointerdown #(start-tab-drag! grid cell-index tab-index %)
                    :on-contextmenu (fn [^js event]
                                      (.preventDefault event)
                                      (.stopPropagation event)
                                      (dispatch [:open-menu {:kind :grid-tab :cell cell-index :tab tab-index
                                                             :x (.-clientX event) :y (.-clientY event)}]))}
     [:button.grid-tab-select {:type "button" :on-click #(dispatch [:select-grid-tab cell-index tab-index])}
      (item-icon state item)
      [:span.grid-tab-label title]]
     [:button.grid-tab-close {:type "button"
                              :title (if session? "Back to the REPL pane" "Back to the cloud")
                              :aria-label (str (if session? "Send " "Unpin ") title (if session? " back to the REPL pane" ""))
                              :on-click #(dispatch [:close-grid-tab cell-index tab-index])}
      icons/close]]))

(defn- session-tools
  "Buttons for the REPL or shell a cell shows, as the REPL pane's own: to
  connect a REPL, stop what runs, and clear the log."
  [dispatch state tab]
  (let [{:keys [kind status pending terminal?]} (repl-state/session state tab)
        repl? (= :repl kind)]
    (list
     (when (and repl? (not (contains? #{:connected :connecting} status)))
       [:button.text-button.grid-cell-text {:type "button" :on-click #(dispatch [:repl-connect tab])} "Connect"])
     (when-not terminal?
       [:button.grid-cell-button {:type "button" :title "Interrupt (Ctrl+C)" :aria-label "Interrupt"
                                  :disabled (not (or (and repl? (seq pending)) (and (= :shell kind) (= :running status))))
                                  :on-click #(dispatch [:repl-interrupt tab])}
        icons/interrupt])
     [:button.grid-cell-button {:type "button" :title "Clear" :aria-label "Clear" :on-click #(dispatch [:repl-clear tab])}
      icons/clear-log])))

(defn- session-key
  "What a session's tools in a cell header depend on."
  [state tab]
  (let [{:keys [kind status pending terminal?]} (repl-state/session state tab)]
    [kind status (boolean (seq pending)) terminal?]))

(defn- header-key [state {:keys [tabs active]}]
  (let [item (get tabs active)]
    [(mapv #(vector (:kind %) (:id %) (item-title state %)) tabs)
     active
     (when (= :page (:kind item)) (:path (first (get-in state [:visible-snapshot :namespaces (:id item) :files]))))
     (when (= :repl (:kind item)) (session-key state (:id item)))]))

(defn- header-children
  "What a cell's header holds: its tabs, a space that carries the cell,
  buttons for what the active tab shows, and the cell's zoom."
  [{:keys [dispatch] :as grid} state cell-index {:keys [tabs active]}]
  (let [{:keys [kind id]} (get tabs active)
        page-path (when (= :page kind)
                    (:path (first (get-in state [:visible-snapshot :namespaces id :files]))))
        factor-of (fn [percent] (/ percent 100))]
    (list
     [:div.grid-tabs {:role "tablist"}
      (map-indexed (fn [tab-index tab] (tab-element grid state cell-index tab-index (= tab-index active) tab)) tabs)]
     [:span.grid-cell-spacer {:title "Drag onto another cell to trade places"}]
     (when (= :window kind)
       [:button.grid-cell-button {:type "button" :title "Reload" :aria-label "Reload" :on-click #(dispatch [:reload-window id])}
        icons/reload])
     (when page-path
       [:button.grid-cell-button {:type "button" :title "Open in VS Code" :aria-label "Open in VS Code"
                                  :on-click #(dispatch [:dive {:path page-path :line 1}])}
        icons/open-file])
     (when (= :repl kind)
       (session-tools dispatch state id))
     (zoom-control/element dispatch "Zoom"
                           {:on-step (fn [steps] [:step-cell-zoom cell-index steps])
                            :on-slide (fn [percent] [:slide-cell-zoom cell-index (factor-of percent)])
                            :on-set (fn [percent] [:set-cell-zoom cell-index (factor-of percent)])}))))

(defn wheel-zoom!
  "Zooms cell `cell-index` a step per notch of a wheel turned with Ctrl
  held, per stretch of a pinch, or per run of small turns adding up to a
  notch. Small turns before a pause count for nothing."
  [{:keys [dispatch wheel]} cell-index ^js event]
  (let [line-pixels 16
        page-pixels 800
        notch-pixels 40
        step-pixels 60
        pause-milliseconds 400
        now (js/performance.now)
        pixels (* (.-deltaY event) (case (.-deltaMode event) 1 line-pixels 2 page-pixels 1))
        {:keys [gathered at]} @wheel
        notch? (>= (js/Math.abs pixels) notch-pixels)
        carried (if (< (- now at) pause-milliseconds) gathered 0)
        steps (if notch?
                (js/Math.sign pixels)
                (js/Math.trunc (/ (+ carried pixels) step-pixels)))
        left-over (if notch? 0 (- (+ carried pixels) (* steps step-pixels)))]
    (reset! wheel {:gathered left-over :at now})
    (when-not (zero? steps)
      (dispatch [:step-cell-zoom cell-index (- steps)]))))

(defn- zoom-on-wheel!
  "Zooms the cell at `cell-index` when the wheel turns with Ctrl held over
  its header, or over a session's body, which takes the wheel itself
  otherwise."
  [grid cell-index ^js event]
  (when (or (.-ctrlKey event) (.-metaKey event))
    (.preventDefault event)
    (.stopPropagation event)
    (wheel-zoom! grid cell-index event)))

(defn- frame-element
  "The frame of the cell at `cell-index`: a section holding its header and
  its body. A press anywhere in it marks the cell as the one last
  clicked, and the wheel turned over it with Ctrl held zooms it."
  [{:keys [dispatch] :as grid} cell-index]
  (let [^js section (dom/element [:section.grid-cell
                                  [:header.grid-cell-header {:on-pointerdown #(start-cell-drag! grid cell-index %)}]
                                  [:div.grid-cell-body]])
        ^js body (dom/find-in section ".grid-cell-body")]
    (.addEventListener section "pointerdown" #(dispatch [:focus-grid-cell cell-index]) #js {:capture true})
    (.addEventListener section "wheel" #(zoom-on-wheel! grid cell-index %) #js {:passive false :capture true})
    {:section section
     :header (dom/find-in section ".grid-cell-header")
     :body body}))

;; The borders between cells

(defn- start-border-drag!
  "Moves `border` with the pointer, then keeps where it stands."
  [{:keys [dispatch placed-area splits]} border ^js event]
  (let [start [(.-clientX event) (.-clientY event)]
        moved (atom nil)]
    (dom/follow-drag! event
                      (fn [dx dy]
                        (let [share (windows-state/share-at (:axis border) @placed-area cell-gap (mapv + start [dx dy]))]
                          (reset! moved (windows-state/moved-splits @splits border share))
                          (dispatch [:preview-grid-splits @moved])))
                      (fn []
                        (when (some? @moved)
                          (dispatch [:set-grid-splits @moved]))))))

(defn- border-element [{:keys [dispatch splits] :as grid} {:keys [axis] :as border}]
  [:div.grid-border {:class (str "is-" (name axis))
                     :title "Drag to resize the cells beside it, or double-click to even them"
                     :on-pointerdown #(start-border-drag! grid border %)
                     :on-dblclick #(dispatch [:set-grid-splits (windows-state/moved-splits @splits border 0.5)])}])

;; Laying the grid out

(defn- rebuild-frames!
  "Builds the frames of `cell-count` cells and the borders between them
  anew, as the number of cells changed."
  [{:keys [^js root frames header-keys] :as grid} cell-count cell-borders]
  (let [built (mapv #(frame-element grid %) (range cell-count))]
    (set! (.-textContent root) "")
    (doseq [{:keys [section]} built]
      (.appendChild root section))
    (doseq [border cell-borders]
      (.appendChild root (dom/element (border-element grid border))))
    (reset! frames built)
    (reset! header-keys (vec (repeat cell-count nil)))))

(defn layout!
  "Places the shown grid's cells and borders this frame, rebuilding the
  frames when the number of cells changes and a header when its tabs
  change, and bringing each cell's focus and zoom control in line in
  place."
  [{:keys [^js root frames header-keys shown-places placed-cells placed-area splits] :as grid} app state]
  (let [shown (windows-state/shown-cells state)
        cell-count (count shown)
        grid-area (available-area app state)
        current-splits (windows-state/valid-splits (get-in state [:grid :splits]))
        rectangles (windows-state/cell-rectangles cell-count grid-area cell-gap current-splits)
        cell-borders (windows-state/borders cell-count grid-area cell-gap current-splits)
        focused (when (> cell-count 1) (get-in state [:grid :focused]))
        rebuilt? (not= cell-count (count @frames))]
    (reset! splits current-splits)
    (reset! placed-area grid-area)
    (when rebuilt?
      (rebuild-frames! grid cell-count cell-borders)
      (reset! shown-places nil))
    (doseq [[cell-index cell] (map-indexed vector shown)
            :let [{:keys [section header]} (get @frames cell-index)
                  wanted (header-key state cell)]]
      ;; A press on a cell focuses it, so the header stays in place while
      ;; the focus moves, keeping a slider dragged from the press.
      (when (not= wanted (get @header-keys cell-index))
        (swap! header-keys assoc cell-index wanted)
        (dom/replace-children! header (header-children grid state cell-index cell))
        (.setAttribute section "data-kind" (name (:kind (windows-state/active-item cell)))))
      (dom/toggle-class! section "is-focused" (= cell-index focused))
      (zoom-control/show! (dom/find-in header ".zoom-control") (js/Math.round (* 100 (:zoom cell)))))
    (when (not= [rectangles cell-borders] @shown-places)
      (reset! shown-places [rectangles cell-borders])
      (doseq [[{:keys [section]} rect] (map vector @frames rectangles)]
        (place! section rect))
      (doseq [[^js element border] (map vector (array-seq (.querySelectorAll root ".grid-border")) cell-borders)]
        (place! element border)))
    (let [placed (mapv (fn [index cell rect {:keys [body]}]
                         {:index index :cell cell :item (windows-state/active-item cell) :rect rect :body (body-of rect)
                          :layer (inc index) :zoom (:zoom cell) :element body})
                       (range)
                       shown
                       rectangles
                       @frames)]
      (swap! (:frame app) assoc :grid-cells placed :grid-area (when (seq placed) grid-area))
      (reset! placed-cells placed))))

;; Pages in cells

(defn- cell-pixels
  "Pixels per line in a cell, the editor's size times the cell's zoom."
  [app zoom]
  (* (camera/reading-pixels app) (or zoom 1)))

(defn- reading-point
  "World position seen at screen point [x y] as far ahead of the camera as
  code shows at `pixels` per line."
  [app [screen-x screen-y] pixels]
  (let [{:keys [width height]} (camera/viewport app)
        {:keys [^js right ^js up ^js forward]} (camera/basis app)
        ^js eye (.-position ^js (:camera app))
        depth (camera/distance-for-pixels-per-unit app pixels)
        world-per-pixel (/ 1 pixels)
        across (* world-per-pixel (- screen-x (* 0.5 width)))
        rise (* world-per-pixel (- (* 0.5 height) screen-y))]
    [(+ (.-x eye) (* depth (.-x forward)) (* across (.-x right)) (* rise (.-x up)))
     (+ (.-y eye) (* depth (.-y forward)) (* across (.-y right)) (* rise (.-y up)))
     (+ (.-z eye) (* depth (.-z forward)) (* across (.-z right)) (* rise (.-z up)))]))

(defn- clamped-scroll
  "`scroll`, in lines from the page's top, kept between the top and where
  the page's end meets the cell's bottom at `pixels` per line. Counting in
  lines keeps the top line steady as the zoom changes."
  [geometry body pixels scroll]
  (let [bottom-margin 3
        most (max 0 (+ bottom-margin (- (:height geometry) (/ (:height body) pixels))))]
    (max 0 (min most (or scroll 0)))))

(defn pinned-pages
  "Where each page in a cell draws this frame, {id {:center :clip}}, at the
  cell's left edge, scrolled with the cell, at the editor's size times the
  cell's zoom."
  [app]
  (let [{:keys [visuals grid-scrolls]} @(:frame app)
        code-margin-pixels 6]
    (into {}
          (keep (fn [{:keys [item body zoom]}]
                  (when (= :page (:kind item))
                    (when-let [{:keys [geometry]} (get visuals (:id item))]
                      (let [pixels (cell-pixels app zoom)
                            scroll (clamped-scroll geometry body pixels (get grid-scrolls (:id item)))
                            center-x (+ (:left body) (* (or zoom 1) code-margin-pixels) (* 0.5 pixels (:width geometry)))
                            center-y (+ (:top body) (* pixels (- (* 0.5 (:height geometry)) scroll)))]
                        [(:id item) {:center (reading-point app [center-x center-y] pixels) :clip body}])))))
          (cells app))))

(defn scroll-page!
  "Scrolls the cell holding page `namespace-id` by `pixels`, down when
  positive."
  [app namespace-id pixels]
  (when-let [{:keys [body zoom]} (cell-of-page app namespace-id)]
    (when-let [geometry (get-in @(:frame app) [:visuals namespace-id :geometry])]
      (let [current (get-in @(:frame app) [:grid-scrolls namespace-id] 0)
            line-pixels (cell-pixels app zoom)]
        (swap! (:frame app) assoc-in [:grid-scrolls namespace-id]
               (clamped-scroll geometry body line-pixels (+ current (/ pixels line-pixels))))))))

(defn- cell-line
  "The cell holding the location's page, with the page's :geometry and
  the :line-y of its line, or nil."
  [app {:keys [namespace-id path line]}]
  (when-let [cell (cell-of-page app namespace-id)]
    (when-let [page-object (pages/page-of (:page-layer app) namespace-id)]
      (assoc cell
             :geometry (get-in page-object [:visual :geometry])
             :line-y (second (pages/line-local-point page-object path line))))))

(defn scroll-to-line!
  "Scrolls the cell holding the location's page so its line stands a
  third of the way down the cell. True when a cell holds the page."
  [app {:keys [namespace-id] :as location}]
  (boolean
   (when-let [{:keys [body zoom geometry line-y]} (cell-line app location)]
     (let [line-pixels (cell-pixels app zoom)
           wanted (- (* 0.5 (:height geometry)) line-y (/ (* 0.33 (:height body)) line-pixels))]
       (swap! (:frame app) assoc-in [:grid-scrolls namespace-id] (clamped-scroll geometry body line-pixels wanted))
       true))))

(defn reveal-line!
  "Scrolls the cell holding the location's page to its line when the line
  is above or below what the cell shows, leaving the cell be when the
  line already shows. True when a cell holds the page."
  [app {:keys [namespace-id] :as location}]
  (boolean
   (when-let [{:keys [body zoom geometry line-y]} (cell-line app location)]
     (let [;; Lines kept between the line and the cell's top or bottom.
           margin 2
           shown-lines (/ (:height body) (cell-pixels app zoom))
           from-top (- (* 0.5 (:height geometry)) line-y)
           scroll (get-in @(:frame app) [:grid-scrolls namespace-id] 0)]
       (when-not (<= (+ scroll margin) from-top (- (+ scroll shown-lines) margin))
         (scroll-to-line! app location))
       true))))

;; Drawing

(defn assign-layers!
  "Puts every part of each page a cell shows on that cell's layer, and
  every other page on the cloud's, so each pass draws only its own pages.
  The caret and marks move between pages, so each frame decides afresh
  while a cell shows a page or did at the last frame; otherwise every part
  already stands on the cloud's layer, where new parts start."
  [app]
  (let [layer-of (into {} (keep (fn [{:keys [item layer]}] (when (= :page (:kind item)) [(:id item) layer]))) (cells app))
        frame (:frame app)]
    (when (or (seq layer-of) (:pages-in-cells? @frame))
      (doseq [page-object (pages/all-pages (:page-layer app))]
        (let [layer (get layer-of (:id page-object) 0)]
          (.traverse ^js (:group page-object) (fn [^js part] (.set (.-layers part) layer)))))
      (swap! frame assoc :pages-in-cells? (boolean (seq layer-of))))))

(defn render-cells!
  "Draws the backdrop over the grid's area, then each cell clipped to its
  body: a page's on the panel color, a window's or session's clear so the
  element behind or above shows."
  [app]
  (when-let [shown (seq (cells app))]
    (let [^js renderer (:renderer app)
          ^js camera (:camera app)
          {backdrop-scene :scene backdrop-camera :camera} (:backdrop app)
          viewport-height (camera/viewport-height app)
          clip-to! (fn [{:keys [left top width height]}]
                     (.setScissor renderer left (- viewport-height top height) width height))
          panel-color (three/Color. (palette/hex-of (:theme-key @(:frame app)) :panel))]
      (.setScissorTest renderer true)
      (clip-to! (:grid-area @(:frame app)))
      (.clear renderer true true false)
      (.render renderer backdrop-scene backdrop-camera)
      (doseq [{:keys [item body layer]} shown]
        (clip-to! body)
        (if (= :page (:kind item))
          (do (.setClearColor renderer panel-color 1)
              (.clear renderer true true false)
              (.set (.-layers camera) layer)
              (.render renderer (:scene app) camera))
          (do (.setClearColor renderer 0x000000 0)
              (.clear renderer true true false))))
      (.set (.-layers camera) 0)
      (.setScissorTest renderer false)
      (.setClearColor renderer 0x000000 1))))
