(ns codecloud.render.gestures
  "Pointer and keyboard input: picking, orbiting, panning, zooming, diving
  into the editor, carrying pages, and stepping along the jump trail."
  (:require [clojure.string :as string]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.camera :as camera]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.flights :as flights]
            [codecloud.render.grid :as grid]
            [codecloud.render.hud :as hud]
            [codecloud.render.inspect-view :as inspect-view]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]
            [codecloud.render.typing :as typing]
            [codecloud.render.windows :as windows]
            ["three" :as three]))

(defn- dispatch! [app event]
  ((:dispatch! app) event))

;; Picking

(defn- body-hit
  "The nearest of the page bodies in `pairs` that the ray meets, with the
  code line there."
  [app ^js raycaster pairs]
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

(defn page-hit
  "The nearest page in the cloud under the pointer, with the code line
  there. Pages in the grid's cells stand on layers of their own, which
  the ray leaves out."
  [app ^js raycaster]
  (body-hit app raycaster (pages/body-meshes (:page-layer app))))

(defn- cell-hit
  "The page grid cell `placed` shows under the pointer, with the code line
  there, met on the cell's own layer."
  [app ^js raycaster {:keys [item layer]}]
  (when (= :page (:kind item))
    (.set (.-layers raycaster) layer)
    (body-hit app raycaster (filter (fn [[_mesh page-object]] (= (:id item) (:id page-object)))
                                    (pages/body-meshes (:page-layer app))))))

(defn- folder-hit
  "The innermost folder cloud whose circle on screen holds the pointer."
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
  "What lies under a pointer position: in the grid, the code of the page
  in the cell there; in the cloud, a line of code, a page, a window, or
  a folder cloud, the nearest of pages and windows first."
  [app ndc-x ndc-y]
  (let [[x y] (screen-of app ndc-x ndc-y)
        raycaster (camera/pointer-ray app ndc-x ndc-y)]
    (if-let [placed (grid/cell-at app x y)]
      (cell-hit app raycaster placed)
      (when-not (grid/covers? app x y)
        (let [page (page-hit app raycaster)
              window (windows/hit (:windows app) raycaster)]
          (cond
            (and window (or (nil? page) (< (:distance window) (:distance page)))) window
            page page
            :else (folder-hit app)))))))

;; Zooming and diving into the editor

(defn- push-dive!
  "Builds dive pressure while scrolling into code at editor size, opening
  the editor when full. Wheel events right after a dive are ignored,
  since trackpads keep scrolling."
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

(defn- wheel-pixels [^js event]
  (let [line-pixels 16
        page-pixels 800]
    (* (.-deltaY event) (case (.-deltaMode event) 1 line-pixels 2 page-pixels 1))))

(defn- release-follow! [app]
  (when (get-in @(:state app) [:presence :following])
    (dispatch! app [:stop-following])))

(defn- note-interaction!
  "Records that the viewer took the camera, which ends an arrival from
  the editor, any pending reframing, and following an agent."
  [app]
  (swap! (:frame app) #(-> %
                           (assoc :last-interaction (js/performance.now) :user-moved? true)
                           (dissoc :arrival)
                           (assoc-in [:pointer :moved?] true)))
  (release-follow! app))

(defn- zoom-or-dive!
  "Zooms toward the pointer. Over code, zooming stops where the code
  reaches the editor's size, and further scrolling dives into the file."
  [app ^js event]
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        pixels (wheel-pixels event)
        zoom-in? (neg? pixels)
        zoom-rate 0.0015
        largest-step 400
        factor (js/Math.pow (+ 1 zoom-rate) (max (- largest-step) (min largest-step pixels)))
        hit (page-hit app (camera/pointer-ray app ndc-x ndc-y))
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

(defn- zoom-cell!
  "Zooms grid cell `placed` for a wheel turned with Ctrl held, closing a
  definition preview Ctrl opened there, as VS Code zooms an editor in place
  of scrolling its hover."
  [app placed ^js event]
  (when (preview-state/shown (:preview @(:state app)))
    (dispatch! app [:end-preview]))
  (grid/wheel-zoom! (:grid app) (:index placed) event))

(defn- on-wheel
  "Over the grid, zooms a cell with Ctrl or a pinch, or scrolls an open
  preview or a page; over the cloud, zooms or dives."
  [app ^js event]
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
  "True when `hit` lands on code drawn as real text, large enough to point
  into."
  [{:keys [kind page]}]
  (let [least-line-pixels 8
        text-showing 0.5]
    (and (= :code kind)
         (>= (:pixels-per-unit page 0) least-line-pixels)
         (> (:text-share page 0) text-showing))))

(defn editable-code?
  "True when `hit` lands on readable code in a file the cloud can edit."
  [app {:keys [node origin] :as hit}]
  (and (readable-code? hit) (edit-session/editable? @(:state app) node (:path origin))))

(defn- editing-buffer [app]
  (let [{:keys [editing buffers]} @(:state app)]
    (get buffers (:path editing))))

(defn- buffer-under
  "The buffer of the file under `hit`, open or read from its source text,
  or nil while the text has not arrived."
  [app {:keys [id origin]}]
  (let [state @(:state app)
        path (:path origin)]
    (or (get-in state [:buffers path])
        (when-let [source-text (some #(when (= path (:path %)) (:text %)) (shown/source-of state id))]
          (assoc (editing-state/buffer source-text) :path path)))))

(defn- begin-editing-at!
  "Puts the caret into the code under `hit`, selecting a word or line as
  `select` says, and stops any camera flight so the code stays the size
  it was clicked at. True when editing began."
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
  "Page-local [x y] where the pointer's ray meets the plane of
  `page-object`, which faces the camera, or nil."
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
         (editing-buffer app)
         local
         (< (second local) (page/code-top (get-in page [:visual :geometry]))))))

(defn- count-press!
  "How many quick presses in one spot this one makes, one to three, for
  choosing a word or a line."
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
  "Places the caret where the pointer went down, extending the selection
  with Shift, or picks a word on the second press and a line on the
  third; dragging extends it."
  [app {:keys [page local]} ^js event presses]
  (navigation/cancel-flight! (:controller app))
  (let [buffer (editing-buffer app)
        position (editing-view/text-position page local buffer true)]
    (case presses
      1 (dispatch! app [:edit :place position (.-shiftKey event)])
      2 (dispatch! app [:edit :select-word position])
      (dispatch! app [:edit :select-line position]))
    (swap! (:frame app) assoc :selecting true)
    (typing/focus! (:input app))))

(defn text-cursor?
  "True when the pointer over `hit` points into text, as it does over code
  a click can edit and over the page being edited."
  [app hit]
  (boolean (and hit (or (editable-code? app hit) (on-edited-page? app hit)))))

(defn- extend-selection! [app]
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        {:keys [editing]} @(:state app)
        buffer (editing-buffer app)]
    (when-let [page-object (when buffer (pages/page-of (:page-layer app) (:namespace-id editing)))]
      (when-let [local (page-plane-local app page-object ndc-x ndc-y)]
        (dispatch! app [:edit :place (editing-view/text-position page-object local buffer true) true])))))

;; Carrying a page

(defn- carry-modifier?
  "True when the pointer goes down with the key that picks pages up, Ctrl,
  Cmd on macOS, or Alt."
  [^js event]
  (or (.-ctrlKey event) (.-metaKey event) (.-altKey event)))

(defn- jump-modifier?
  "True when the pointer goes down with Ctrl or Cmd, whose click on a
  name goes to its definition, as in the editor."
  [^js event]
  (and (or (.-ctrlKey event) (.-metaKey event)) (not (.-altKey event))))

(defn- word-under
  "The word under `hit` as the caret's word rule reads it, for a click
  the lexer finds no name under."
  [app {:keys [node page origin local] :as hit}]
  (when-let [buffer (buffer-under app hit)]
    (when-let [position (editing-view/text-position page local buffer false)]
      (let [language (some #(when (= (:path origin) (:path %)) (:language %)) (:files node))
            [[line start] [_ end]] (editing-state/word-range buffer position language)]
        (subs (nth (:lines buffer) line) start end)))))

(defn- jump-to-name!
  "Asks for the definition of the name the inspect key lights under `hit`,
  returning true when there was one. Language features answer on pages they
  read, listing uses with Shift. The jump keeps the place it leaves."
  [app {:keys [id origin references?] :as hit}]
  (let [place (inspect-view/name-place app hit)
        written (or (:text place) (word-under app hit))
        {:keys [x y]} (:pointer @(:frame app))
        request {:namespace-id id :name written :x x :y y
                 :from {:path (:path origin) :line (:line origin) :view (flights/view-on-page app id)}}
        through-editor? (and place (editor-features/reads-through-editor? (:language-id place)))]
    (when (and written (re-find #"[A-Za-z_]" written))
      (dispatch! app (cond
                       (and through-editor? references?) [:list-references (merge request (select-keys place [:path :line :column]))]
                       through-editor? [:jump-through-editor (merge request (select-keys place [:path :line :column]))]
                       :else [:jump-to-name request]))
      true)))

(defn- plane-point
  "Where the pointer's ray meets the plane through `point` facing the
  camera, or nil."
  [app [x y z] ndc-x ndc-y]
  (let [^js raycaster (camera/pointer-ray app ndc-x ndc-y)
        ^js normal (.negate (.getWorldDirection ^js (:camera app) (three/Vector3.)))
        ^js plane (.setFromNormalAndCoplanarPoint (three/Plane.) normal (three/Vector3. x y z))
        ^js meeting (three/Vector3.)]
    (when (.intersectPlane (.-ray raycaster) plane meeting)
      (camera/vector-of meeting))))

(defn- start-carry!
  "Picks up the page under the pointer unless it is lifted, returning
  whether it did. With Ctrl or Cmd over readable code, a click that never
  moves goes to the definition of the name there instead."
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
                :jump (when (and (jump-modifier? event) (readable-code? hit)) (assoc hit :references? (.-shiftKey event)))})
        true))))

(defn- carry-to-pointer!
  "Keeps the carried page's grab point under the pointer, measuring the
  offset from its layout position, and notes once the pointer has moved
  far enough to make the press a carry."
  [app ^js event]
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
  "The step along the trail of jumps that a mouse's back or forward button
  asks for, or nil for any other button."
  [^js event]
  (case (.-button event)
    3 :go-back
    4 :go-forward
    nil))

(defn- on-trail-button
  "Steps back or forward along the trail of jumps as a mouse's back or
  forward button comes up, keeping the button's own navigation, and
  anything listening behind the cloud, from taking it."
  [app ^js event]
  (when-let [step (trail-button event)]
    (.preventDefault event)
    (.stopPropagation event)
    (when (= "mouseup" (.-type event))
      (dispatch! app [step]))))

;; Pointer

(defn update-pointer!
  "Keeps the pointer's place, and whether the inspect key and the keys
  showing a page as committed are held, from a pointer event."
  [app ^js event]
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
  "Follows the modifier keys going down or up while the pointer rests, so
  what the inspect key lights, and a page shown as committed, show or go
  without the pointer moving."
  [app ^js event]
  (when (contains? #{"Control" "Meta" "Alt" "Shift"} (.-key event))
    (swap! (:frame app) #(-> %
                             (assoc :inspect-key? (typing/inspect-key? event)
                                    :committed-key? (typing/committed-key? event))
                             (assoc-in [:pointer :moved?] true)))))

(defn- on-pointer-down
  "Starts a selection on the edited page, a carry with Ctrl or Alt, a drag
  that orbits or pans, or a scroll over a page in the grid. A press on the
  grid's gaps or a mouse's back or forward button does nothing here."
  [app ^js event]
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
                                         :jump (when (and hit (jump-modifier? event) (readable-code? hit))
                                                 (assoc hit :references? (.-shiftKey event)))})))))

(defn- pass-to-window-cell!
  "Lets the window in the grid cell under the pointer take it, as an editor
  group takes the pointer in VS Code."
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
    {:kind :sky :x x :y y}))

(defn- click-event [hit]
  (case (:kind hit)
    (:code :namespace) [:click-namespace (:id hit)]
    :folder [:click-folder (:path hit)]
    [:click-empty]))

(defn- on-pointer-up
  "Ends a selection, drag, or carry, or clicks. A click on editable code
  places the caret at once, or with Ctrl or Cmd goes to a definition;
  other clicks wait so a double-click's first half lifts nothing."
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
              hit (pick app ndc-x ndc-y)
              double-click-window 240]
          (case button
            0 (when-not (or (and jump (jump-to-name! app jump))
                            (and (editable-code? app hit) (begin-editing-at! app hit nil)))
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
  "Flies to the page, folder, or whole cloud under the pointer. On the
  page being edited, the presses themselves chose a word instead."
  [app ^js event]
  (update-pointer! app event)
  (swap! (:frame app) dissoc :pending-click)
  (let [{:keys [ndc-x ndc-y]} (:pointer @(:frame app))
        hit (pick app ndc-x ndc-y)]
    (when-not (or (and (contains? #{:code :namespace} (:kind hit)) (on-edited-page? app hit))
                  (let [{:keys [x y]} (:pointer @(:frame app))] (grid/covers? app x y)))
      (case (:kind hit)
        (:code :namespace) (dispatch! app [:double-click-namespace (:id hit)])
        :folder (dispatch! app [:frame-directory (:path hit)])
        :window (do (dispatch! app [:fly-to-window (:id hit)])
                    (windows/activate! (:windows app) (:id hit)))
        (dispatch! app [:frame-all])))))

;; Keyboard

(defn- typing? [^js event]
  (contains? #{"INPUT" "TEXTAREA"} (.. event -target -tagName)))

(defn- on-key-down
  "Answers the cloud's keys, unless the viewer is typing, holds a
  modifier, or has just opened search and is about to type into it."
  [app ^js event]
  (when-not (or (typing? event) (.-ctrlKey event) (.-metaKey event) (.-altKey event)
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
                    ("a" "A") (dispatch! app [:toggle-arrange-panel])
                    ("r" "R") (dispatch! app [:toggle-repl])
                    ("q" "Q") (dispatch! app [:toggle-assistant])
                    ("g" "G") (dispatch! app [:toggle-grid])
                    ("t" "T") (dispatch! app [:toggle-auto-hide-bars])
                    ("i" "I") (dispatch! app [:toggle-inspector-hidden])
                    ("f" "F") (dispatch! app [:toggle-following])
                    ("c" "C") (dispatch! app [:pick-command-for-page-in-hand])
                    "?" (dispatch! app [:toggle-legend])
                    "[" (dispatch! app [:step-spread -1])
                    "]" (dispatch! app [:step-spread 1])
                    ("+" "=") (navigation/zoom-about! controller (navigation/target-position controller) zoom-in-factor)
                    "-" (navigation/zoom-about! controller (navigation/target-position controller) zoom-out-factor)
                    ::unhandled)]
      (when-not (= ::unhandled handled)
        (.preventDefault event)))))

(defn- begin-editing-at-top!
  "Puts the caret at the start of the first file of page `id`, brought
  closer, for a find opened over it."
  [app id]
  (when-let [page-object (pages/page-of (:page-layer app) id)]
    (let [{:keys [columns rows]} (get-in page-object [:visual :geometry])]
      (when-let [path (:path (first (get-in @(:state app) [:visible-snapshot :namespaces id :files])))]
        (navigation/cancel-flight! (:controller app))
        (dispatch! app [:begin-editing {:namespace-id id :path path :position [0 0] :columns columns :rows rows}])
        (typing/focus! (:input app))))))

(defn- open-find!
  "Opens the find over the edited file. With none edited, it first puts the
  caret on the page in hand, at the pointer or at the top of its first file;
  a page that cannot be edited says why."
  [app replace?]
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
        (dispatch! app [:open-find {:replace? replace?}])))))

(defn- find-options
  "The find `event` opens: {:replace? false} for Ctrl+F, Cmd+F on macOS,
  {:replace? true} for Ctrl+H, Cmd+Option+F on macOS, or nil for any
  other key."
  [^js event]
  (let [mac? (typing/mac?)
        command? (if mac? (.-metaKey event) (.-ctrlKey event))
        typed (string/lower-case (.-key event))
        plain? (and command? (not (.-altKey event)) (not (.-shiftKey event)))]
    (cond
      (and plain? (= "f" typed)) {:replace? false}
      (and plain? (not mac?) (= "h" typed)) {:replace? true}
      (and mac? command? (.-altKey event) (= "KeyF" (.-code event))) {:replace? true})))

(defn- on-find-keys
  "Takes the find's keys before VS Code sees them while no field holds the
  keyboard: Ctrl+F or Ctrl+H opens the find, and F3 steps through the
  matches while it is open."
  [app ^js event]
  (when-not (typing? event)
    (if-let [{:keys [replace?]} (find-options event)]
      (do (.preventDefault event)
          (.stopPropagation event)
          (open-find! app replace?))
      (when (and (= "F3" (.-key event)) (get-in @(:state app) [:find :open?]))
        (.preventDefault event)
        (.stopPropagation event)
        (dispatch! app [:find-step (if (.-shiftKey event) :previous :next)])))))

(defn- trail-key
  "The step along the trail of jumps that `event` asks for, Alt+Left back
  and Alt+Right forward, or nil, as while the viewer types."
  [^js event]
  (when (and (.-altKey event) (not (.-ctrlKey event)) (not (.-metaKey event)) (not (.-shiftKey event))
             (not (typing? event)))
    (case (.-key event)
      "ArrowLeft" :go-back
      "ArrowRight" :go-forward
      nil)))

(defn- on-trail-keys
  "Takes Alt+Left and Alt+Right before anything else in the cloud sees
  them, VS Code included, whose own keys for going back and forward would
  leave the cloud for another editor."
  [app ^js event]
  (when-let [step (trail-key event)]
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [step])))

(defn- page-command-keys?
  "True for Ctrl+Alt+R, or Cmd+Option+R on macOS, which offer the commands
  to run for the page in hand."
  [^js event]
  (and (= "KeyR" (.-code event)) (.-altKey event) (not (.-shiftKey event)) (not (.-repeat event))
       (if (typing/mac?)
         (and (.-metaKey event) (not (.-ctrlKey event)))
         (and (.-ctrlKey event) (not (.-metaKey event))))))

(defn- on-page-command-keys
  "Takes the page command keys before the rest of the cloud and VS Code, so
  neither a pane holding the keyboard nor another extension's keybinding
  keeps them."
  [app ^js event]
  (when (page-command-keys? event)
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [:pick-command-for-page-in-hand])))

(defn departure
  "The camera's view as a go-to flies it off, for the trail of jumps to
  return to: kept on the page in the middle of the view, however that page
  moves after, or else where the camera looks."
  [app]
  (let [{:keys [kind id]} (pick app 0 0)
        view (when (#{:code :namespace} kind) (flights/view-on-page app id))]
    (if view
      {:namespace-id id :view view}
      (flights/camera-place app))))

(defn- whole-cloud-keys?
  "True for Ctrl+Alt+H, which shows the whole cloud as Home does, for
  keyboards whose Home key sits under Num Lock."
  [^js event]
  (and (= "KeyH" (.-code event)) (.-ctrlKey event) (.-altKey event)
       (not (.-shiftKey event)) (not (.-metaKey event)) (not (.-repeat event)) (not (typing? event))))

(defn- on-whole-cloud-keys
  "Takes Ctrl+Alt+H before VS Code sees it."
  [app ^js event]
  (when (whole-cloud-keys? event)
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch! app [:frame-all])))

(defn attach!
  "Listens for input on the cloud's canvas and the window."
  [app]
  (let [^js canvas (.-domElement ^js (:renderer app))]
    (.addEventListener canvas "wheel" #(on-wheel app %) #js {:passive false})
    (.addEventListener canvas "pointerdown" #(on-pointer-down app %))
    ;; While a file is edited, a press anywhere on the canvas, whether it
    ;; places the caret, orbits, or lands off the code, leaves the keyboard
    ;; with the text area, which the canvas would otherwise take as the
    ;; press's default.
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
    (.addEventListener js/window "keydown" #(on-page-command-keys app %) true)
    (.addEventListener js/window "keydown" #(on-trail-keys app %) true)
    (.addEventListener js/window "keydown" #(on-whole-cloud-keys app %) true)
    (.addEventListener js/window "keydown" #(on-find-keys app %) true)
    (doseq [event-type ["mousedown" "mouseup" "auxclick"]]
      (.addEventListener js/window event-type #(on-trail-button app %) true))
    (.addEventListener js/window "keydown" #(on-key-down app %))
    (.addEventListener js/window "keydown" #(note-inspect-key! app %))
    (.addEventListener js/window "keyup" #(note-inspect-key! app %))
    (.addEventListener js/window "blur" #(swap! (:frame app) (fn [frame]
                                                               (-> frame
                                                                   (assoc :inspect-key? false :committed-key? false)
                                                                   (assoc-in [:pointer :moved?] true)))))))
