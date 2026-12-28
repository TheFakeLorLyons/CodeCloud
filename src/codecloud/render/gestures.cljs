(ns codecloud.render.gestures
  "Pointer and keyboard input: picking, orbiting, zooming, diving into the
  editor, carrying pages, and the cloud's keys."
  (:require [clojure.string :as string]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.camera :as camera]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.flights :as flights]
            [codecloud.render.grid :as grid]
            [codecloud.render.hud :as hud]
            [codecloud.render.inspect-view :as inspect-view]
            [codecloud.render.models :as models]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]
            [codecloud.render.typing :as typing]
            [codecloud.render.windows :as windows]
            ["three" :as three]))

(defn- dispatch! [app event]
  ((:dispatch! app) event))

;; Picking

(defn- body-hit [app ^js raycaster pairs]
  (let [page-of-mesh (js/Map.)]
    (doseq [[mesh page-object] pairs] (.set page-of-mesh mesh page-object))
    (when-let [^js hit (first (array-seq (.intersectObjects raycaster (into-array (map first pairs)) false)))]
      (let [page-object (.get page-of-mesh (.-object hit))
            display-mode (:display-mode @(:state app))
            local (pages/local-point page-object (.-uv hit) display-mode)
            line (when (= :code display-mode) (pages/line-at-point page-object local))]
        (cond-> {:kind (if line :code :namespace)
                 :id (:id page-object)
                 :page page-object
                 :local local
                 :point (camera/vector-of (.-point hit))
                 :distance (.-distance hit)
                 :node (get-in @(:state app) [:visible-snapshot :namespaces (:id page-object)])}
          line (assoc :origin (:origin line) :panel-line (:panel-line line)))))))

(defn- nearest-hit [hits]
  (when-let [found (seq (remove nil? hits))]
    (apply min-key :distance found)))

(defn- solid-hit
  "A page, or the part of a model before it. Leaves out pages in the grid,
  which are on layers of their own."
  [app ^js raycaster]
  (nearest-hit [(body-hit app raycaster (pages/body-meshes (:page-layer app)))
                (models/hit (:models app) app raycaster)]))

(defn- page-hit [app ^js raycaster]
  (when-let [hit (solid-hit app raycaster)]
    (when-not (= :part (:kind hit)) hit)))

(defn- cell-hit
  "Also has the cell's :zoom."
  [app ^js raycaster {:keys [item layer zoom]}]
  (when (= :page (:kind item))
    (.set (.-layers raycaster) layer)
    (some-> (body-hit app raycaster (filter (fn [[_mesh page-object]] (= (:id item) (:id page-object)))
                                            (pages/body-meshes (:page-layer app))))
            (assoc :zoom zoom))))

(defn- folder-hit
  "The innermost whose circle on screen holds the pointer."
  [app]
  (let [{:keys [pointer folder-screens]} @(:frame app)
        {:keys [x y]} pointer
        largest-share 1.4
        reach 0.82
        smallest-pixels 18]
    (when-let [[path {:keys [center]}]
               (->> folder-screens
                    (filter (fn [[_path {:keys [screen-x screen-y radius-pixels on-screen?]}]]
                              (and on-screen?
                                   (< smallest-pixels radius-pixels (* largest-share (camera/viewport-height app)))
                                   (< (js/Math.hypot (- x screen-x) (- y screen-y)) (* reach radius-pixels)))))
                    (sort-by (comp :radius-pixels val))
                    first)]
      {:kind :folder :path path :point center})))

(defn- screen-of [app ndc-x ndc-y]
  (let [{:keys [width height]} (camera/viewport app)]
    [(* 0.5 (+ 1 ndc-x) width) (* 0.5 (- 1 ndc-y) height)]))

(defn pick
  "What is under the pointer: a page and its line, a window, a part of a
  model, a folder cloud, or nothing."
  [app ndc-x ndc-y]
  (let [[x y] (screen-of app ndc-x ndc-y)
        raycaster (camera/pointer-ray app ndc-x ndc-y)]
    (if-let [placed (grid/cell-at app x y)]
      (cell-hit app raycaster placed)
      (when-not (grid/covers? app x y)
        (or (nearest-hit [(solid-hit app raycaster) (windows/hit (:windows app) raycaster)])
            (folder-hit app))))))

(defn- pick-by-click
  "As `pick`, and also a model's detailed parts, and its ground where
  nothing else is."
  [app ndc-x ndc-y]
  (let [quick (pick app ndc-x ndc-y)
        [x y] (screen-of app ndc-x ndc-y)
        part (when-not (grid/covers? app x y)
               (models/hit-by-click (:models app) app (camera/pointer-ray app ndc-x ndc-y)))]
    (if (and quick (:ground? part))
      quick
      (or (nearest-hit [(when (:distance quick) quick) part]) quick))))

;; Zooming and diving into the editor

(defn- push-dive!
  "Opens the editor when full. Trackpads keep scrolling after a dive, so
  events right after one don't count."
  [app hit wheel-pixels]
  (let [now (js/performance.now)
        {:keys [pressure last-push resting-until]} (:dive @(:frame app))
        elapsed (/ (- now (or last-push now)) 1000)
        next-pressure (zoom/press-dive (or pressure 0) wheel-pixels elapsed)
        rest-milliseconds 1200]
    (cond
      (< now (or resting-until 0)) nil
      (>= next-pressure 1) (do (swap! (:frame app) assoc
                                      :dive {:pressure 0
                                             :last-push now
                                             :resting-until (+ now rest-milliseconds)}
                                      :dived {:namespace-id (:id hit)})
                               (dispatch! app [:dive (:origin hit)]))
      :else (swap! (:frame app) assoc :dive {:pressure next-pressure :last-push now}))))

(defn wheel-pixels [^js event]
  (let [line-pixels 16
        page-pixels 800]
    (* (.-deltaY event) (case (.-deltaMode event) 1 line-pixels 2 page-pixels 1))))

(defn- release-follow! [app]
  (when (get-in @(:state app) [:presence :following])
    (dispatch! app [:stop-following])))

(defn- note-interaction!
  "The viewer has taken the camera, so arrivals, reframing, and following stop."
  [app]
  (swap! (:frame app) #(-> %
                           (assoc :last-interaction (js/performance.now) :user-moved? true)
                           (dissoc :arrival)
                           (assoc-in [:pointer :moved?] true)))
  (release-follow! app))

(defn- zoom-or-dive!
  "Over code, zooming stops at the editor's size and more scrolling dives
  into the file."
  [app ^js event]
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        pixels (wheel-pixels event)
        zoom-in? (neg? pixels)
        zoom-rate 0.0015
        largest-step 400
        factor (js/Math.pow (+ 1 zoom-rate) (max (- largest-step) (min largest-step pixels)))
        hit (solid-hit app (camera/pointer-ray app ndc-x ndc-y))
        controller (:controller app)
        editor-pixels (camera/reading-pixels app)
        code-pixels (when (= :code (:kind hit)) (get-in hit [:page :pixels-per-unit]))
        at-floor? (and zoom-in? code-pixels (>= code-pixels (* 0.97 editor-pixels)))
        floor-factor (if (and zoom-in? code-pixels)
                       (min 1 (max factor (/ code-pixels editor-pixels)))
                       factor)]
    (note-interaction! app)
    (cond
      at-floor? (push-dive! app hit pixels)
      hit (navigation/zoom-about! controller (:point hit) floor-factor)
      :else (navigation/zoom-about! controller (navigation/focus-point-under controller ndc-x ndc-y) factor))))

(defn- zoom-cell! [app placed ^js event]
  (when (preview-state/shown (:preview @(:state app)))
    (dispatch! app [:end-preview]))
  (grid/wheel-zoom! (:grid app) (:index placed) event))

(defn- on-wheel [app ^js event]
  (.preventDefault event)
  (let [{:keys [x y]} (:pointer @(:frame app))
        placed (grid/cell-at app x y)]
    (cond
      (and placed (or (.-ctrlKey event) (.-metaKey event))) (zoom-cell! app placed event)
      (hud/scroll-preview! (:hud app) (wheel-pixels event)) nil
      (= :page (get-in placed [:item :kind])) (grid/scroll-page! app (get-in placed [:item :id]) (wheel-pixels event))
      (grid/covers? app x y) nil
      :else (zoom-or-dive! app event))))

;; Pointing into code

(defn readable-code?
  "On text large enough to point into."
  [{:keys [kind page]}]
  (let [least-line-pixels 8
        text-showing 0.5]
    (and (= :code kind)
         (>= (:pixels-per-unit page 0) least-line-pixels)
         (> (:text-share page 0) text-showing))))

(defn- editable-code? [app {:keys [node origin] :as hit}]
  (and (readable-code? hit) (edit-session/editable? @(:state app) node (:path origin))))

(defn- buffer-under
  "From the source text when none is open, or nil before it arrives."
  [app {:keys [id origin]}]
  (let [state @(:state app)
        path (:path origin)]
    (or (get-in state [:buffers path])
        (when-let [source-text (some #(when (= path (:path %)) (:text %)) (file-texts/source-of state id))]
          (assoc (editing-state/buffer source-text) :path path)))))

(defn- begin-editing-at!
  "`select` is :word, :line, or nil. True when editing began."
  [app {:keys [id page origin local] :as hit} select]
  (let [path (:path origin)
        buffer (buffer-under app hit)
        position (when buffer (editing-view/text-position page local buffer false))
        {:keys [columns rows]} (get-in page [:visual :geometry])]
    (when position
      (navigation/cancel-flight! (:controller app))
      (dispatch! app [:begin-editing {:namespace-id id :path path :position position :select select
                                      :columns columns :rows rows}])
      (typing/focus! (:input app))
      true)))

(defn- page-plane-local
  "Page-local [x y], or nil."
  [app page-object ndc-x ndc-y]
  (let [^js raycaster (camera/pointer-ray app ndc-x ndc-y)
        {:keys [^js right ^js up ^js forward]} (camera/basis app)
        [center-x center-y center-z] (:position page-object)
        ^js center (three/Vector3. center-x center-y center-z)
        ^js plane (.setFromNormalAndCoplanarPoint (three/Plane.) (.negate (.clone forward)) center)
        ^js meeting (three/Vector3.)]
    (when (.intersectPlane (.-ray raycaster) plane meeting)
      (let [^js offset (.sub meeting center)]
        [(.dot offset right) (.dot offset up)]))))

(defn- on-edited-page? [app {:keys [id page local]}]
  (let [{:keys [editing]} @(:state app)]
    (and (= id (:namespace-id editing))
         (shown/edited-buffer @(:state app))
         local
         (< (second local) (page/code-top (get-in page [:visual :geometry]))))))

(defn count-press!
  "One to three quick presses in one spot."
  [app ^js event]
  (let [now (js/performance.now)
        {:keys [at x y presses]} (:last-press @(:frame app))
        quick-milliseconds 450
        near-pixels 5
        presses (if (and at (< (- now at) quick-milliseconds)
                         (< (js/Math.hypot (- (.-clientX event) x) (- (.-clientY event) y)) near-pixels))
                  (min 3 (inc presses))
                  1)]
    (swap! (:frame app) assoc :last-press {:at now :x (.-clientX event) :y (.-clientY event) :presses presses})
    presses))

(defn- start-selecting!
  "Shift extends the selection. The second press takes a word, the third a line."
  [app {:keys [page local]} ^js event presses]
  (navigation/cancel-flight! (:controller app))
  (let [buffer (shown/edited-buffer @(:state app))
        position (editing-view/text-position page local buffer true)]
    (case presses
      1 (dispatch! app [:edit :place position (.-shiftKey event)])
      2 (dispatch! app [:edit :select-word position])
      (dispatch! app [:edit :select-line position]))
    (swap! (:frame app) assoc :selecting true)
    (typing/focus! (:input app))))

(defn text-cursor? [app hit]
  (boolean (and hit (or (editable-code? app hit) (on-edited-page? app hit)))))

(defn- extend-selection! [app]
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        {:keys [editing]} @(:state app)
        buffer (shown/edited-buffer @(:state app))]
    (when-let [page-object (when buffer (pages/page-of (:page-layer app) (:namespace-id editing)))]
      (when-let [local (page-plane-local app page-object ndc-x ndc-y)]
        (dispatch! app [:edit :place (editing-view/text-position page-object local buffer true) true])))))

;; Carrying a page

(defn- carry-modifier?
  "Ctrl, Cmd, or Alt."
  [^js event]
  (or (.-ctrlKey event) (.-metaKey event) (.-altKey event)))

(defn- jump-to-name!
  "With Shift, asks for uses instead. True when there was a name."
  [app {:keys [id origin references?] :as hit}]
  (let [{:keys [x y]} (:pointer @(:frame app))]
    (when-let [named (inspect-view/name-place app hit)]
      (dispatch! app [(if references? :list-references :jump-to-name)
                      (assoc named
                             :namespace-id id :x x :y y
                             :from {:path (:path origin) :line (:line origin) :view (flights/view-on-page app id)})])
      true)))

(defn- plane-point
  "On the plane through the point, facing the camera, or nil."
  [app [x y z] ndc-x ndc-y]
  (let [^js raycaster (camera/pointer-ray app ndc-x ndc-y)
        ^js normal (.negate (.getWorldDirection ^js (:camera app) (three/Vector3.)))
        ^js plane (.setFromNormalAndCoplanarPoint (three/Plane.) normal (three/Vector3. x y z))
        ^js meeting (three/Vector3.)]
    (when (.intersectPlane (.-ray raycaster) plane meeting)
      (camera/vector-of meeting))))

(defn- start-carry!
  "True when a page was picked up. A Ctrl+click that never moves goes to
  the name's definition instead."
  [app {:keys [id point] :as hit} ^js event]
  (let [lifted? (contains? (flights/lifted-ids app) id)]
    (when-let [center (and (not lifted?) (:position (pages/page-of (:page-layer app) id)))]
      (let [[point-x point-y point-z] point
            [center-x center-y center-z] center]
        (swap! (:frame app) assoc :carried
               {:id id
                :grab [(- point-x center-x) (- point-y center-y) (- point-z center-z)]
                :plane-anchor point
                :offset (get-in @(:state app) [:moved-pages id] [0 0 0])
                :start [(.-clientX event) (.-clientY event)]
                :jump (when (and (typing/inspect-key? event) (readable-code? hit)) (assoc hit :references? (.-shiftKey event)))})
        true))))

(defn- carry-to-pointer! [app ^js event]
  (let [{:keys [carried pointer]} @(:frame app)
        {:keys [id grab plane-anchor start]} carried
        [start-x start-y] start
        carry-threshold 4]
    (when (> (js/Math.hypot (- (.-clientX event) start-x) (- (.-clientY event) start-y)) carry-threshold)
      (swap! (:frame app) assoc-in [:carried :moved?] true))
    (when-let [[meeting-x meeting-y meeting-z] (plane-point app plane-anchor (:ndc-x pointer) (:ndc-y pointer))]
      (when-let [[anchor-x anchor-y anchor-z] (or (:layout-position (pages/page-of (:page-layer app) id))
                                                  (placement/anchor-of app id))]
        (let [[grab-x grab-y grab-z] grab]
          (swap! (:frame app) assoc-in [:carried :offset]
                 [(- meeting-x grab-x anchor-x) (- meeting-y grab-y anchor-y) (- meeting-z grab-z anchor-z)]))))))

(defn- set-down-carried! [app]
  (when-let [{:keys [id offset]} (:carried @(:frame app))]
    (swap! (:frame app) dissoc :carried)
    (dispatch! app [:move-page id offset])))

;; The mouse's back and forward buttons

(defn- trail-button
  "A mouse's back or forward button, as a step or nil."
  [^js event]
  (case (.-button event)
    3 :go-back
    4 :go-forward
    nil))

(defn- on-trail-button [app ^js event]
  (when-let [step (trail-button event)]
    (.preventDefault event)
    (.stopPropagation event)
    (when (= "mouseup" (.-type event))
      (dispatch! app [step]))))

;; Pointer

(defn update-pointer! [app ^js event]
  (let [^js bounds (.getBoundingClientRect ^js (.-domElement ^js (:renderer app)))
        x (- (.-clientX event) (.-left bounds))
        y (- (.-clientY event) (.-top bounds))]
    (swap! (:frame app) #(-> %
                             (assoc :inspect-key? (typing/inspect-key? event)
                                    :committed-key? (typing/committed-key? event))
                             (update :pointer assoc
                                     :x x :y y
                                     :inside? true
                                     :ndc-x (- (* 2 (/ x (.-width bounds))) 1)
                                     :ndc-y (- 1 (* 2 (/ y (.-height bounds))))
                                     :moved? true)))))

(defn- note-inspect-key!
  "Updates what is lit when the key changes and the pointer doesn't."
  [app ^js event]
  (when (contains? #{"Control" "Meta" "Alt" "Shift"} (.-key event))
    (swap! (:frame app) #(-> %
                             (assoc :inspect-key? (typing/inspect-key? event)
                                    :committed-key? (typing/committed-key? event))
                             (assoc-in [:pointer :moved?] true)))))

(defn- on-pointer-down [app ^js event]
  (update-pointer! app event)
  (let [{:keys [x y ndc-x ndc-y]} (:pointer @(:frame app))
        placed (grid/cell-at app x y)
        left? (zero? (.-button event))
        presses (when left? (count-press! app event))
        hit (when left?
              (if placed
                (cell-hit app (camera/pointer-ray app ndc-x ndc-y) placed)
                (page-hit app (camera/pointer-ray app ndc-x ndc-y))))]
    (swap! (:frame app) dissoc :arrival)
    (when-not (or (trail-button event) (and (nil? placed) (grid/covers? app x y)))
      (.setPointerCapture ^js (.-target event) (.-pointerId event))
      (cond
        (and hit (not (carry-modifier? event)) (on-edited-page? app hit))
        (start-selecting! app hit event presses)

        (and hit (nil? placed) (carry-modifier? event) (start-carry! app hit event))
        nil

        :else
        (swap! (:frame app) assoc :drag {:button (.-button event)
                                         :shift? (.-shiftKey event)
                                         :start [(.-clientX event) (.-clientY event)]
                                         :last [(.-clientX event) (.-clientY event)]
                                         :last-move (js/performance.now)
                                         :moved? false
                                         :scrolls (get-in placed [:item :id])
                                         :jump (when (and hit (typing/inspect-key? event) (readable-code? hit))
                                                 (assoc hit :references? (.-shiftKey event)))})))))

(defn- pass-to-window-cell!
  "As an editor group takes the pointer in VS Code."
  [app]
  (let [{:keys [x y]} (:pointer @(:frame app))
        {:keys [item body index]} (grid/cell-at app x y)]
    (when (and (= :window (:kind item))
               (<= (:top body) y))
      (windows/activate! (:windows app) (:id item))
      (dispatch! app [:focus-grid-cell index]))))

(defn- on-pointer-move [app ^js event]
  (update-pointer! app event)
  (cond
    (:selecting @(:frame app)) (extend-selection! app)
    (:carried @(:frame app)) (carry-to-pointer! app event)
    (nil? (:drag @(:frame app))) (pass-to-window-cell! app)
    :else
    (when-let [{:keys [button shift? start scrolls] previous :last :as drag} (:drag @(:frame app))]
      (let [[start-x start-y] start
            [last-x last-y] previous
            delta-x (- (.-clientX event) last-x)
            delta-y (- (.-clientY event) last-y)
            drag-threshold 4
            moved? (or (:moved? drag)
                       (> (js/Math.hypot (- (.-clientX event) start-x) (- (.-clientY event) start-y)) drag-threshold))]
        (when moved?
          (release-follow! app)
          (cond
            scrolls (grid/scroll-page! app scrolls (- delta-y))
            (or (= 2 button) (= 1 button) shift?) (navigation/pan! (:controller app) delta-x delta-y (camera/viewport-height app))
            :else (navigation/orbit! (:controller app) delta-x delta-y (camera/viewport-height app))))
        (swap! (:frame app) assoc
               :last-interaction (if moved? (js/performance.now) (:last-interaction @(:frame app)))
               :user-moved? (or (:user-moved? @(:frame app)) moved?)
               :drag (assoc drag :last [(.-clientX event) (.-clientY event)]
                            :last-move (js/performance.now)
                            :moved? moved?))))))

(defn- menu-for [hit {:keys [x y]}]
  (case (:kind hit)
    (:code :namespace) {:kind :page :id (:id hit) :x x :y y}
    :folder {:kind :folder :path (:path hit) :x x :y y}
    :window {:kind :window :id (:id hit) :x x :y y}
    :part {:kind :part :id (get-in hit [:part :window-id]) :part (select-keys hit [:part :made-by]) :x x :y y}
    {:kind :sky :x x :y y}))

(defn- click-event [hit]
  (case (:kind hit)
    (:code :namespace) [:click-namespace (:id hit)]
    :folder [:click-folder (:path hit)]
    :part [:click-part (:part hit)]
    [:click-empty]))

(defn- on-pointer-up
  "A click on editable code places the caret at once. Others wait, so a
  double-click's first half lifts nothing."
  [app ^js _event]
  (cond
    (:selecting @(:frame app)) (swap! (:frame app) dissoc :selecting)
    (and (get-in @(:frame app) [:carried :jump]) (not (get-in @(:frame app) [:carried :moved?])))
    (let [hit (get-in @(:frame app) [:carried :jump])]
      (swap! (:frame app) dissoc :carried)
      (jump-to-name! app hit))
    (:carried @(:frame app)) (set-down-carried! app)
    :else
    (when-let [{:keys [moved? last-move button jump]} (:drag @(:frame app))]
      (swap! (:frame app) assoc :drag nil)
      (let [pause-limit 90]
        (navigation/release-drag! (:controller app) (> (- (js/performance.now) last-move) pause-limit)))
      (when-not moved?
        (let [{:keys [ndc-x ndc-y] :as pointer} (:pointer @(:frame app))
              hit (pick-by-click app ndc-x ndc-y)
              double-click-window 240]
          (case button
            0 (when-not (or (and jump (jump-to-name! app jump))
                            (and (editable-code? app hit) (begin-editing-at! app hit nil))
                            (when (and (readable-code? hit) (shown/history? @(:state app)))
                              (dispatch! app [:refuse-in-history])
                              true))
                (let [click-id (js/performance.now)]
                  (swap! (:frame app) assoc :pending-click click-id)
                  (js/setTimeout (fn []
                                   (when (= click-id (:pending-click @(:frame app)))
                                     (swap! (:frame app) dissoc :pending-click)
                                     ;; A click on a window lets it take the pointer.
                                     (if (= :window (:kind hit))
                                       (windows/activate! (:windows app) (:id hit))
                                       (dispatch! app (click-event hit)))))
                                 double-click-window)))
            2 (dispatch! app [:open-menu (menu-for hit pointer)])
            nil))))))

(defn- on-double-click
  "On the edited page, the presses have already selected a word."
  [app ^js event]
  (update-pointer! app event)
  (swap! (:frame app) dissoc :pending-click)
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        hit (pick-by-click app ndc-x ndc-y)]
    (when-not (or (and (contains? #{:code :namespace} (:kind hit)) (on-edited-page? app hit))
                  (let [{:keys [x y]} (:pointer @(:frame app))] (grid/covers? app x y)))
      (case (:kind hit)
        (:code :namespace) (dispatch! app [:double-click-namespace (:id hit)])
        :folder (dispatch! app [:frame-directory (:path hit)])
        :window (do (dispatch! app [:fly-to-window (:id hit)])
                    (windows/activate! (:windows app) (:id hit)))
        :part (dispatch! app (if-let [place (:place hit)]
                               [:bring-code-to-part (:part hit) place]
                               [:fly-to-window (get-in hit [:part :window-id])]))
        (dispatch! app [:frame-all])))))

;; Keyboard

(defn- on-key-down [app ^js event]
  (when-not (or (typing/uses-key? event) (.-ctrlKey event) (.-metaKey event) (.-altKey event)
                (and (get-in @(:state app) [:search :open?]) (not= "Escape" (.-key event))))
    (let [controller (:controller app)
          zoom-in-factor 0.8
          zoom-out-factor 1.25
          handled (case (.-key event)
                    "/" (dispatch! app [:open-search])
                    "Escape" (do (windows/deactivate! (:windows app))
                                 (dispatch! app [:escape]))
                    "Home" (dispatch! app [:frame-all])
                    "ArrowLeft" (dispatch! app [:step-history -1])
                    "ArrowRight" (dispatch! app [:step-history 1])
                    " " (dispatch! app [:toggle-playback])
                    ("n" "N") (dispatch! app [:toggle-display-mode])
                    ("a" "A") (dispatch! app [:toggle-pane :arrange])
                    ("v" "V") (dispatch! app [:toggle-pane :views])
                    ("r" "R") (dispatch! app [:toggle-repl])
                    ("g" "G") (dispatch! app [:toggle-grid])
                    ("h" "H") (dispatch! app [:toggle :auto-hide-bars?])
                    ("t" "T") (dispatch! app [:toggle-pane :tours])
                    ("l" "L") (dispatch! app [:toggle :lines-hidden?])
                    ("i" "I") (dispatch! app [:toggle :inspector-hidden?])
                    ("f" "F") (dispatch! app [:toggle-following])
                    ("c" "C") (dispatch! app [:toggle-pane :coworkers])
                    "?" (dispatch! app [:toggle-legend])
                    "[" (dispatch! app [:step-spread -1])
                    "]" (dispatch! app [:step-spread 1])
                    ("+" "=") (navigation/zoom-about! controller (navigation/target-position controller) zoom-in-factor)
                    "-" (navigation/zoom-about! controller (navigation/target-position controller) zoom-out-factor)
                    ::unhandled)]
      (when-not (= ::unhandled handled)
        (.preventDefault event)))))

(defn- begin-editing-at-top!
  "For a find opened over the page."
  [app id]
  (when-let [page-object (pages/page-of (:page-layer app) id)]
    (let [{:keys [geometry own-geometry]} (:visual page-object)
          {:keys [columns rows]} (or own-geometry geometry)]
      (when-let [path (:path (first (get-in @(:state app) [:visible-snapshot :namespaces id :files])))]
        (navigation/cancel-flight! (:controller app))
        (dispatch! app [:begin-editing {:namespace-id id :path path :position [0 0] :columns columns :rows rows}])
        (typing/focus! (:input app))))))

(defn- open-find!
  "With no file being edited, starts editing the page in hand, or says why
  it can't."
  [app options]
  (let [{:keys [editing focused-id notices]} @(:state app)
        {:keys [ndc-x ndc-y inside?]} (:pointer @(:frame app))
        hit (when (and (nil? editing) inside?) (pick app ndc-x ndc-y))
        pointed? (and (editable-code? app hit) (or (nil? focused-id) (= focused-id (:id hit))))]
    (cond
      editing nil
      pointed? (begin-editing-at! app hit nil)
      focused-id (begin-editing-at-top! app focused-id))
    (let [after @(:state app)]
      (when (or (:editing after) (identical? notices (:notices after)))
        (dispatch! app [:open-find options])))))

(defn- find-options
  "{:replace?} for Ctrl+F and Ctrl+H, Cmd+F and Cmd+Option+F on macOS, else nil."
  [^js event]
  (let [mac? (typing/mac?)
        command? (if mac? (.-metaKey event) (.-ctrlKey event))
        typed (string/lower-case (.-key event))
        plain? (and command? (not (.-altKey event)) (not (.-shiftKey event)))]
    (cond
      (and plain? (= "f" typed)) {:replace? false}
      (and plain? (not mac?) (= "h" typed)) {:replace? true}
      (and mac? command? (.-altKey event) (= "KeyF" (.-code event))) {:replace? true})))

(defn on-find-keys
  "Ahead of VS Code, while no field has the keyboard. `open!` takes the app
  and {:replace?}."
  [app open! ^js event]
  (when-not (typing/uses-key? event)
    (if-let [options (find-options event)]
      (do (.preventDefault event)
          (.stopPropagation event)
          (open! app options))
      (when (and (= "F3" (.-key event)) (get-in @(:state app) [:find :open?]))
        (.preventDefault event)
        (.stopPropagation event)
        (dispatch! app [:find-step (if (.-shiftKey event) :previous :next)])))))

(defn- trail-key
  "Alt+Left or Alt+Right, as a step or nil."
  [^js event]
  (when (and (.-altKey event) (not (.-ctrlKey event)) (not (.-metaKey event)) (not (.-shiftKey event))
             (not (typing/uses-key? event)))
    (case (.-key event)
      "ArrowLeft" :go-back
      "ArrowRight" :go-forward
      nil)))

(defn- on-trail-keys
  "Ahead of VS Code, whose own keys would leave the cloud."
  [app ^js event]
  (when-let [step (trail-key event)]
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [step])))

(defn- page-command-keys?
  "Ctrl+Alt+R, Cmd+Option+R on macOS."
  [^js event]
  (and (= "KeyR" (.-code event)) (.-altKey event) (not (.-shiftKey event)) (not (.-repeat event))
       (if (typing/mac?)
         (and (.-metaKey event) (not (.-ctrlKey event)))
         (and (.-ctrlKey event) (not (.-metaKey event))))))

(defn- on-page-command-keys
  "Ahead of panes and VS Code."
  [app ^js event]
  (when (page-command-keys? event)
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [:pick-command-for-page-in-hand])))

(defn- line-to-keep
  "The line under the pointer, or the last one there on a page that the
  held keys show as committed."
  [app namespace-id]
  (let [{:keys [pointer last-pointed-line]} @(:frame app)
        {:keys [id page local]} (pick app (:ndc-x pointer) (:ndc-y pointer))]
    (or (when (= id namespace-id) (pages/line-beside page local))
        (when (= namespace-id (:namespace-id last-pointed-line)) last-pointed-line))))

(defn- on-side-by-side-keys
  "Ctrl+Shift+D, Cmd+Shift+D on macOS. VS Code has the keys when the
  pointer is on neither a changed page nor one of an earlier commit."
  [app ^js event]
  (when (and (= "KeyD" (.-code event))
             (typing/committed-key? event)
             (get-in @(:frame app) [:pointer :inside?]))
    (when-let [namespace-id (committed-view/pointed-page @(:state app))]
      (.preventDefault event)
      (.stopPropagation event)
      (when-not (.-repeat event)
        (dispatch! app [:toggle-side-by-side (line-to-keep app namespace-id)])
        ;; The keys are still down, and would show a page just put away as
        ;; committed.
        (swap! (:frame app) assoc :committed-key? false)))))

(defn departure
  "Where the camera is, for the jump trail. On the page in the middle of
  the view, however it moves later, or else the point it looks at."
  [app]
  (let [{:keys [kind id]} (pick app 0 0)
        view (when (#{:code :namespace} kind) (flights/view-on-page app id))]
    (if view
      {:namespace-id id :view view}
      (flights/camera-place app))))

(defn- whole-cloud-keys?
  "Ctrl+Alt+H, for keyboards with Home under Num Lock."
  [^js event]
  (and (= "KeyH" (.-code event)) (.-ctrlKey event) (.-altKey event)
       (not (.-shiftKey event)) (not (.-metaKey event)) (not (.-repeat event)) (not (typing/uses-key? event))))

(defn- on-whole-cloud-keys [app ^js event]
  (when (whole-cloud-keys? event)
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [:frame-all])))

(defn attach! [app]
  (let [^js canvas (.-domElement ^js (:renderer app))
        ;; During a tour the cloud is out of sight, and so are its keys.
        in-cloud (fn [handle!] (fn [event] (when-not (tour-state/touring? @(:state app)) (handle! app event))))]
    (.addEventListener canvas "wheel" #(on-wheel app %) #js {:passive false})
    (.addEventListener canvas "pointerdown" #(on-pointer-down app %))
    ;; While a file is edited, a press on the canvas leaves the keyboard with
    ;; the text area.
    (.addEventListener canvas "mousedown" (fn [^js event]
                                           (when (:editing @(:state app))
                                             (.preventDefault event))))
    (.addEventListener canvas "pointermove" #(on-pointer-move app %))
    (.addEventListener canvas "pointerup" #(on-pointer-up app %))
    (.addEventListener canvas "pointercancel" #(swap! (:frame app) dissoc :drag :carried))
    (.addEventListener canvas "pointerleave" #(swap! (:frame app) assoc-in [:pointer :inside?] false))
    (.addEventListener canvas "pointerenter" #(update-pointer! app %))
    (.addEventListener canvas "dblclick" #(on-double-click app %))
    (.addEventListener canvas "contextmenu" #(.preventDefault ^js %))
    (doseq [handle! [on-page-command-keys on-whole-cloud-keys #(on-find-keys %1 open-find! %2) on-side-by-side-keys]]
      (.addEventListener js/window "keydown" (in-cloud handle!) true))
    (.addEventListener js/window "keydown" #(on-trail-keys app %) true)
    (doseq [event-type ["mousedown" "mouseup" "auxclick"]]
      (.addEventListener js/window event-type #(on-trail-button app %) true))
    (.addEventListener js/window "keydown" (in-cloud on-key-down))
    (.addEventListener js/window "keydown" #(note-inspect-key! app %))
    (.addEventListener js/window "keyup" #(note-inspect-key! app %))
    (.addEventListener js/window "blur" #(swap! (:frame app) (fn [frame]
                                                               (-> frame
                                                                   (assoc :inspect-key? false :committed-key? false)
                                                                   (assoc-in [:pointer :moved?] true)))))))
