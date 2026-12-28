(ns codecloud.render.grid
  "The grid of up to four cells. A cell has a header of tabs and a body,
  where pages draw, windows show through, and sessions stand."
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

(def ^:private header-pixels 32)

(def ^:private cell-gap 10)

(defn create-grid
  "Goes first in `hud-root`, so panes and menus stay above."
  [^js hud-root dispatch]
  (let [^js root (dom/element [:div.hud-grid])]
    (.insertBefore hud-root root (.-firstChild hud-root))
    {:root root
     :dispatch dispatch
     ;; :frames are the cells' elements, and :cells what `cells` returns.
     :shown (atom {:frames [] :cells [] :area nil :places nil :splits windows-state/even-splits
                   :wheel {:gathered 0 :at 0}})}))

;; Where the cells fall

(defn- title-bottom []
  (let [published (.getPropertyValue (.-style (.-documentElement js/document)) "--title-bottom")
        parsed (js/parseFloat published)]
    (if (js/isNaN parsed) 64 parsed)))

(defn- available-area
  "Beside the dock, between the title and the timeline unless those hide
  themselves."
  [app {:keys [auto-hide-bars?]}]
  (let [{:keys [height]} (camera/viewport app)
        margin 16
        least-top 64
        timeline-pixels 84
        top (if auto-hide-bars? margin (max least-top (+ (title-bottom) 8)))
        bottom (if auto-hide-bars? (- height margin) (- height timeline-pixels))
        [open-left open-right] (camera/open-span app)
        left (+ open-left margin)
        right (- open-right margin)]
    {:left left :top top :width (max 120 (- right left)) :height (max 120 (- bottom top))}))

(defn- body-of [{:keys [left top width height]}]
  {:left left :top (+ top header-pixels) :width width :height (max 1 (- height header-pixels))})

(defn- inside? [{:keys [left top width height]} x y]
  (and (<= left x (+ left width)) (<= top y (+ top height))))

(defn- cells
  "[{:index :cell :item :rect :body :layer :zoom :element}] this frame,
  :item being the shown tab."
  [app]
  (:cells @(:shown (:grid app))))

(defn cell-at [app x y]
  (some #(when (inside? (:rect %) x y) %) (cells app)))

(defn shown-area
  "nil while no cell shows."
  [app]
  (let [{:keys [cells area]} @(:shown (:grid app))]
    (when (seq cells) area)))

(defn covers?
  "Gaps included."
  [app x y]
  (boolean (some-> (shown-area app) (inside? x y))))

(defn- cell-showing [app kind id]
  (some #(when (and (= kind (get-in % [:item :kind])) (= id (get-in % [:item :id]))) %) (cells app)))

(defn cell-of-page
  "nil for a page on a tab not shown."
  [app namespace-id]
  (cell-showing app :page namespace-id))

(defn cell-of-window [app window-id]
  (cell-showing app :window window-id))

(defn session-bodies
  "{tab {:element :zoom}}."
  [app]
  (into {}
        (keep (fn [{:keys [item element zoom]}]
                (when (= :repl (:kind item)) [(:id item) {:element element :zoom zoom}])))
        (cells app)))

;; The cells' headers

(defn item-title [state {:keys [kind id]}]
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

(defn- mark-drop-target! [shown source-index target-index]
  (doseq [[frame-index {:keys [section]}] (map-indexed vector (:frames @shown))]
    (dom/toggle-class! section "is-drop-target" (and (= frame-index target-index) (not= frame-index source-index)))))

(defn- start-cell-drag!
  "Trades places with the cell it is dropped on."
  [{:keys [dispatch shown]} index ^js event]
  (when (and (zero? (.-button event)) (not (.closest (.-target event) "button, input, .grid-tab, .zoom-control")))
    (let [start [(.-clientX event) (.-clientY event)]
          least-pixels 4
          target (atom nil)
          ^js section (get-in @shown [:frames index :section])]
      (dom/toggle-class! section "is-carried" true)
      (dom/follow-drag! event
                        (fn [dx dy]
                          (when (> (js/Math.hypot dx dy) least-pixels)
                            (let [[x y] (mapv + start [dx dy])]
                              (reset! target (some #(when (inside? (:rect %) x y) (:index %)) (:cells @shown)))
                              (mark-drop-target! shown index @target))))
                        (fn []
                          (mark-drop-target! shown index nil)
                          (dom/toggle-class! section "is-carried" false)
                          (when (some? @target)
                            (dispatch [:move-cell index @target])))))))

(defn- start-tab-drag!
  "A press that hardly moves stays a click."
  [{:keys [dispatch shown]} cell-index tab-index ^js event]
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
                        (reset! target (some #(when (inside? (:rect %) x y) (:index %)) (:cells @shown)))
                        (mark-drop-target! shown cell-index @target))))
          stop! (fn stop! [_]
                  (.removeEventListener tab "pointermove" on-move)
                  (.removeEventListener tab "pointerup" stop!)
                  (.removeEventListener tab "pointercancel" stop!)
                  (when @carrying?
                    (mark-drop-target! shown cell-index nil)
                    (dom/toggle-class! tab "is-carried" false)
                    (when (and (some? @target) (not= cell-index @target))
                      (dispatch [:move-grid-tab cell-index tab-index @target]))))]
      (.addEventListener tab "pointermove" on-move)
      (.addEventListener tab "pointerup" stop!)
      (.addEventListener tab "pointercancel" stop!))))

(defn- tab-element [{:keys [dispatch] :as grid} state cell-index tab-index active? item]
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

(defn- session-tools [dispatch state tab]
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

(defn- session-key [state tab]
  (let [{:keys [kind status pending terminal?]} (repl-state/session state tab)]
    [kind status (boolean (seq pending)) terminal?]))

(defn- header-key [state {:keys [tabs active]}]
  (let [item (get tabs active)]
    [(mapv #(vector (:kind %) (:id %) (item-title state %)) tabs)
     active
     (when (= :page (:kind item)) (:path (first (get-in state [:visible-snapshot :namespaces (:id item) :files]))))
     (when (= :repl (:kind item)) (session-key state (:id item)))]))

(defn- header-children [{:keys [dispatch] :as grid} state cell-index {:keys [tabs active]}]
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
  "One step per notch. Small turns add up until a pause."
  [{:keys [dispatch shown]} cell-index ^js event]
  (let [line-pixels 16
        page-pixels 800
        notch-pixels 40
        step-pixels 60
        pause-milliseconds 400
        now (js/performance.now)
        pixels (* (.-deltaY event) (case (.-deltaMode event) 1 line-pixels 2 page-pixels 1))
        {:keys [gathered at]} (:wheel @shown)
        notch? (>= (js/Math.abs pixels) notch-pixels)
        carried (if (< (- now at) pause-milliseconds) gathered 0)
        steps (if notch?
                (js/Math.sign pixels)
                (js/Math.trunc (/ (+ carried pixels) step-pixels)))
        left-over (if notch? 0 (- (+ carried pixels) (* steps step-pixels)))]
    (swap! shown assoc :wheel {:gathered left-over :at now})
    (when-not (zero? steps)
      (dispatch [:step-cell-zoom cell-index (- steps)]))))

(defn- zoom-on-wheel!
  "With Ctrl held."
  [grid cell-index ^js event]
  (when (or (.-ctrlKey event) (.-metaKey event))
    (.preventDefault event)
    (.stopPropagation event)
    (wheel-zoom! grid cell-index event)))

(defn- frame-element [{:keys [dispatch] :as grid} cell-index]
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

(defn- start-border-drag! [{:keys [dispatch shown]} border ^js event]
  (let [start [(.-clientX event) (.-clientY event)]
        moved (atom nil)]
    (dom/follow-drag! event
                      (fn [dx dy]
                        (let [{:keys [area splits]} @shown
                              share (windows-state/share-at (:axis border) area cell-gap (mapv + start [dx dy]))]
                          (reset! moved (windows-state/moved-splits splits border share))
                          (dispatch [:preview-grid-splits @moved])))
                      (fn []
                        (when (some? @moved)
                          (dispatch [:set-grid-splits @moved]))))))

(defn- border-element [{:keys [dispatch shown] :as grid} {:keys [axis] :as border}]
  [:div.grid-border {:class (str "is-" (name axis))
                     :title "Drag to resize the cells beside it, or double-click to even them"
                     :on-pointerdown #(start-border-drag! grid border %)
                     :on-dblclick #(dispatch [:set-grid-splits (windows-state/moved-splits (:splits @shown) border 0.5)])}])

;; Laying the grid out

(defn- rebuild-frames! [{:keys [^js root shown] :as grid} cell-count cell-borders]
  (let [built (mapv #(frame-element grid %) (range cell-count))]
    (set! (.-textContent root) "")
    (doseq [{:keys [section]} built]
      (.appendChild root section))
    (doseq [border cell-borders]
      (.appendChild root (dom/element (border-element grid border))))
    (swap! shown assoc :frames built :places nil)))

(defn layout!
  "Rebuilds frames when the number of cells changes, and a header when its tabs do."
  [{:keys [^js root shown] :as grid} app state]
  (let [state-cells (windows-state/shown-cells state)
        cell-count (count state-cells)
        grid-area (available-area app state)
        current-splits (windows-state/valid-splits (get-in state [:grid :splits]))
        rectangles (windows-state/cell-rectangles cell-count grid-area cell-gap current-splits)
        cell-borders (windows-state/borders cell-count grid-area cell-gap current-splits)
        focused (when (> cell-count 1) (get-in state [:grid :focused]))]
    (swap! shown assoc :splits current-splits :area grid-area)
    (when (not= cell-count (count (:frames @shown)))
      (rebuild-frames! grid cell-count cell-borders))
    (doseq [[cell-index cell] (map-indexed vector state-cells)
            :let [{:keys [section header header-shown]} (get-in @shown [:frames cell-index])
                  wanted (header-key state cell)]]
      ;; A press focuses its cell, so the header must stay in place, or a
      ;; slider dragged from the press would go.
      (when (not= wanted header-shown)
        (swap! shown assoc-in [:frames cell-index :header-shown] wanted)
        (dom/replace-children! header (header-children grid state cell-index cell))
        (.setAttribute section "data-kind" (name (:kind (windows-state/active-item cell)))))
      (dom/toggle-class! section "is-focused" (= cell-index focused))
      (zoom-control/show! (dom/find-in header ".zoom-control") (js/Math.round (* 100 (:zoom cell)))))
    (dom/on-change! shown :places [rectangles cell-borders]
                    (fn []
                      (doseq [[{:keys [section]} rect] (map vector (:frames @shown) rectangles)]
                        (place! section rect))
                      (doseq [[^js element border] (map vector (array-seq (.querySelectorAll root ".grid-border")) cell-borders)]
                        (place! element border))))
    (swap! shown assoc :cells
           (mapv (fn [index cell rect {:keys [body]}]
                   {:index index :cell cell :item (windows-state/active-item cell) :rect rect :body (body-of rect)
                    :layer (inc index) :zoom (:zoom cell) :element body})
                 (range)
                 state-cells
                 rectangles
                 (:frames @shown)))))

;; Pages in cells

(defn- cell-pixels
  "Pixels per line at the cell's zoom."
  [app zoom]
  (* (camera/reading-pixels app) (or zoom 1)))

(defn- reading-point
  "World point under a screen point, as far away as code shows at `pixels`
  per line."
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
  "In lines, so the top line stays put as the zoom changes."
  [geometry body pixels scroll]
  (let [bottom-margin 3
        most (max 0 (+ bottom-margin (- (:height geometry) (/ (:height body) pixels))))]
    (max 0 (min most (or scroll 0)))))

(defn pinned-pages
  "{id {:center :clip}}."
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
  "Positive is down."
  [app namespace-id pixels]
  (when-let [{:keys [body zoom]} (cell-of-page app namespace-id)]
    (when-let [geometry (get-in @(:frame app) [:visuals namespace-id :geometry])]
      (let [current (get-in @(:frame app) [:grid-scrolls namespace-id] 0)
            line-pixels (cell-pixels app zoom)]
        (swap! (:frame app) assoc-in [:grid-scrolls namespace-id]
               (clamped-scroll geometry body line-pixels (+ current (/ pixels line-pixels))))))))

(defn- cell-line [app {:keys [namespace-id path line]}]
  (when-let [cell (cell-of-page app namespace-id)]
    (when-let [page-object (pages/page-of (:page-layer app) namespace-id)]
      (assoc cell
             :geometry (get-in page-object [:visual :geometry])
             :line-y (second (pages/line-local-point page-object path line))))))

(defn scroll-to-line!
  "A third of the way down. True when a cell holds the page."
  [app {:keys [namespace-id] :as location}]
  (boolean
   (when-let [{:keys [body zoom geometry line-y]} (cell-line app location)]
     (let [line-pixels (cell-pixels app zoom)
           wanted (- (* 0.5 (:height geometry)) line-y (/ (* 0.33 (:height body)) line-pixels))]
       (swap! (:frame app) assoc-in [:grid-scrolls namespace-id] (clamped-scroll geometry body line-pixels wanted))
       true))))

(defn reveal-line!
  "Only when the line doesn't show. True when a cell holds the page."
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
  "Each pass draws one layer. The caret and marks move between pages, so
  this runs every frame while a cell shows a page."
  [app]
  (let [layer-of (into {} (keep (fn [{:keys [item layer]}] (when (= :page (:kind item)) [(:id item) layer]))) (cells app))
        frame (:frame app)]
    (when (or (seq layer-of) (:pages-in-cells? @frame))
      (doseq [page-object (pages/all-pages (:page-layer app))]
        (let [layer (get layer-of (:id page-object) 0)]
          (.traverse ^js (:group page-object) (fn [^js part] (.set (.-layers part) layer)))))
      (swap! frame assoc :pages-in-cells? (boolean (seq layer-of))))))

(defn render-cells!
  "Clear for a window or session, so the element behind or above shows."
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
      (clip-to! (shown-area app))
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
