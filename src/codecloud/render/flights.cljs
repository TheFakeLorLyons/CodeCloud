(ns codecloud.render.flights
  "Camera flights, and lifts that bring a page or folder toward the viewer."
  (:require ["three" :as three]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.camera :as camera]
            [codecloud.render.grid :as grid]
            [codecloud.render.models :as models]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]
            [codecloud.render.windows :as windows]))

(defn- examine!
  "Pages in front of `id` step aside while the camera rests on it. nil for none."
  [app id]
  (swap! (:frame app) assoc :examined-id id))

(defn frame-everything!
  "With the windows and models, clear of the side panes."
  [app duration]
  (when (placement/ready? app)
    (let [all-extents (concat (placement/extents app)
                              (windows/extents (:windows app) app)
                              (models/extents (:models app)))
          center (placement/center app all-extents)
          distance (camera/fitting-distance app center all-extents)]
      (examine! app nil)
      (camera/fly-to! app center distance duration))))

(declare offset-function)

(defn- page-center
  "Where the page is drawn, or else belongs."
  [app id]
  (or (:position (pages/page-of (:page-layer app) id))
      (placement/target-of app id)))

(defn settled-center
  "Where the page comes to rest, lifted or moved by hand."
  [app id]
  (if-let [home (placement/target-of app id)]
    (mapv + home ((offset-function app) id home))
    (page-center app id)))

(defn- point-on-page
  "Pages face the camera, so their axes are its right and up."
  [app [x y z] [local-x local-y]]
  (let [{:keys [right up]} (camera/basis app)]
    [(+ x (* local-x (.-x right)) (* local-y (.-x up)))
     (+ y (* local-x (.-y right)) (* local-y (.-y up)))
     (+ z (* local-x (.-z right)) (* local-y (.-z up)))]))

(defn- page-point [app id local-point]
  (when-let [center (page-center app id)]
    (point-on-page app center local-point)))

(defn fly-to-page!
  "Fills the open view, but never larger than the editor's size."
  [app id]
  (when-let [{:keys [geometry]} (when-not (grid/cell-of-page app id) (get-in @(:frame app) [:visuals id]))]
    (when-let [position (placement/target-of app id)]
      (let [distance (camera/distance-for-pixels-per-unit
                      app (min (camera/open-fitting-pixels-per-unit app (:width geometry) (:height geometry))
                               (camera/reading-pixels app)))]
        (examine! app id)
        (camera/fly-to! app position distance 1.0)))))

(defn- to-versions-middle
  "How far left of a line's code its two versions meet, side by side."
  [{:keys [own-side] {:keys [gutter-characters character-width column-width]} :geometry}]
  (- (+ (* gutter-characters character-width) (* 0.5 page/column-gap))
     (if (= :old own-side) (+ column-width page/column-gap) 0)))

(defn- flown-to-line!
  "False when the page has no place yet."
  [app {:keys [namespace-id path line]} reading-share duration]
  (let [page-object (pages/page-of (:page-layer app) namespace-id)
        center (when page-object (settled-center app namespace-id))]
    (if-not center
      false
      (let [[line-x line-y] (pages/line-local-point page-object path line)
            {:keys [geometry line-rows] :as visual} (:visual page-object)
            {:keys [code-characters character-width]} geometry
            pixels-per-unit (* reading-share (camera/reading-pixels app))
            ;; Pixels between the line's start and the left of the open view.
            ;; Code that fits is centered.
            margin-pixels 56
            reach (max 0 (/ (- (* 0.5 (camera/open-width app)) margin-pixels) pixels-per-unit))
            reading-x (if line-rows
                        (- line-x (to-versions-middle visual))
                        (+ line-x (min reach (* 0.5 code-characters character-width))))
            point (point-on-page app center [reading-x line-y])
            distance (camera/distance-for-pixels-per-unit app pixels-per-unit)
            {:keys [right up]} (camera/basis app)]
        (examine! app namespace-id)
        (navigation/fly-to! (:controller app)
                            (-> point
                                (camera/shifted right (camera/panel-shift app distance))
                                (camera/shifted up (- (camera/band-shift app distance))))
                            distance duration)
        true))))

(defn fly-to-line!
  "Scrolls the grid cell when the page is in one. Waits for a page without a place."
  [app location reading-share duration]
  (let [frames-waited 40]
    (if (or (grid/scroll-to-line! app location) (flown-to-line! app location reading-share duration))
      (swap! (:frame app) dissoc :waiting-flight)
      (swap! (:frame app) assoc :waiting-flight {:location location :reading-share reading-share :duration duration
                                                 :frames-left frames-waited}))))

(defn view-on-page
  "The camera's view in page units, so a flight can return however the page
  moved. nil in the grid or without a place."
  [app id]
  (when-not (grid/cell-of-page app id)
    (when-let [[center-x center-y center-z :as center] (settled-center app id)]
      (let [{:keys [^js right ^js up ^js forward]} (camera/basis app)
            [target-x target-y target-z] (navigation/target-position (:controller app))
            ^js offset (three/Vector3. (- target-x center-x) (- target-y center-y) (- target-z center-z))]
        {:local [(.dot offset right) (.dot offset up)]
         :distance (camera/depth-along (:camera app) forward center)}))))

(defn- flown-to-view!
  "False when the page has no place."
  [app id {:keys [local distance]} duration]
  (if-let [center (settled-center app id)]
    (do (examine! app id)
        (navigation/fly-to! (:controller app) (point-on-page app center local) distance duration)
        true)
    false))

(defn camera-place
  "For the jump trail, when no page is in the middle of the view."
  [{:keys [controller]}]
  {:camera {:target (navigation/target-position controller) :distance (navigation/distance controller)}})

(defn fly-to-view! [app {:keys [target distance]} duration]
  (navigation/fly-to! (:controller app) target distance duration))

(defn return-to!
  "Goes back to the view kept with `place`, or to its line."
  [app {:keys [namespace-id view] :as place} reading-share duration]
  (when-not (and view
                 (not (grid/cell-of-page app namespace-id))
                 (flown-to-view! app namespace-id view duration))
    (fly-to-line! app place reading-share duration)))

(defn reveal-line!
  "Moves only when the line is off screen or under a bar, or when a page
  side by side has either version of it off screen."
  [app {:keys [namespace-id path line] :as location}]
  (when-not (grid/reveal-line! app location)
    (when-let [{:keys [screen-x screen-y pixels-per-unit] :as page-object} (pages/page-of (:page-layer app) namespace-id)]
      (when (pos? pixels-per-unit)
        (let [[line-x line-y] (pages/line-local-point page-object path line)
              {:keys [geometry line-rows] :as visual} (:visual page-object)
              x (+ screen-x (* pixels-per-unit (cond-> line-x line-rows (- (to-versions-middle visual)))))
              y (- screen-y (* pixels-per-unit line-y))
              {:keys [width height]} (camera/viewport app)
              ;; Room for the toolbar and find bar at the top, and the
              ;; timeline at the bottom.
              top-room 150
              bottom-room 120
              side-room (if line-rows (* pixels-per-unit (:column-width geometry)) 24)
              glide-seconds 0.35
              dx (if (< side-room x (- width side-room)) 0 (- x (* 0.5 width)))
              dy (if (< top-room y (- height bottom-room)) 0 (- y (* 0.5 (+ top-room (- height bottom-room)))))]
          (when-not (and (zero? dx) (zero? dy))
            (let [{:keys [right up]} (camera/basis app)
                  controller (:controller app)]
              (navigation/fly-to! controller
                                  (-> (navigation/target-position controller)
                                      (camera/shifted right (/ dx pixels-per-unit))
                                      (camera/shifted up (- (/ dy pixels-per-unit))))
                                  (navigation/distance controller)
                                  glide-seconds))))))))

(defn advance-waiting-flight!
  "Gives up after a while."
  [app]
  (when-let [{:keys [location reading-share duration frames-left]} (:waiting-flight @(:frame app))]
    (if (or (flown-to-line! app location reading-share duration) (<= frames-left 1))
      (swap! (:frame app) dissoc :waiting-flight)
      (swap! (:frame app) update-in [:waiting-flight :frames-left] dec))))

(defn frame-directory! [app directory]
  (when-let [{:keys [center radius]} (placement/folder-extent app directory)]
    (let [{:keys [width height]} (camera/viewport app)]
      (examine! app nil)
      (navigation/fly-to! (:controller app) center
                          (zoom/framing-distance radius navigation/field-of-view (/ width height))
                          1.0))))

;; Arriving from the editor

(defn- arrival-point
  "The line the viewer left, across the middle of the code."
  [app {:keys [namespace-id path line]}]
  (when-let [{:keys [geometry] :as visual} (get-in @(:frame app) [:visuals namespace-id])]
    (let [[line-x line-y] (page/line-point visual path line)
          reading-x (+ line-x (* 0.5 (:code-characters geometry) (:character-width geometry)))]
      (page-point app namespace-id [reading-x line-y]))))

(defn- hold-arrival!
  "Code stays the size the editor last showed, following the page while the
  layout settles."
  [app {:keys [text-scale] :as arrival}]
  (when-let [point (arrival-point app arrival)]
    (let [default-threshold-percent 150
          scale (or text-scale (zoom/arrival-text-scale default-threshold-percent))]
      (navigation/jump-to! (:controller app) point
                           (camera/distance-for-pixels-per-unit app (* scale (camera/reading-pixels app)))))))

(defn arrive!
  "Stays on the line until the code shows, then draws back."
  [app {:keys [namespace-id] :as arrival}]
  (swap! (:frame app) dissoc :dived)
  (when (get-in @(:frame app) [:visuals namespace-id])
    (hold-arrival! app arrival)
    (examine! app namespace-id)
    (swap! (:frame app) assoc :arrival (assoc arrival :started-at (js/performance.now)))))

(defn- draw-back!
  "Until the page fills about half the view."
  [app namespace-id]
  (when-let [{:keys [geometry]} (get-in @(:frame app) [:visuals namespace-id])]
    (when-let [position (page-center app namespace-id)]
      (let [controller (:controller app)
            page-share 0.6
            least-draw-back 1.8
            duration 2.6]
        (navigation/fly-to! controller position
                            (max (* least-draw-back (navigation/distance controller))
                                 (camera/distance-for-pixels-per-unit
                                  app (* page-share (camera/fitting-pixels-per-unit app (:width geometry) (:height geometry)))))
                            duration)))))

(defn return-from-dive!
  "When the cloud's tab comes back without an arrival, as after VS Code's Go Back."
  [app]
  (when-let [{:keys [namespace-id]} (:dived @(:frame app))]
    (swap! (:frame app) dissoc :dived)
    (when-not (:arrival @(:frame app))
      (draw-back! app namespace-id))))

(defn advance-arrival!
  "Leaving the editor should read as one zoom out."
  [app now]
  (when-let [{:keys [namespace-id started-at] :as arrival} (:arrival @(:frame app))]
    (let [shown-text-share 0.6
          text-ready? (> (:text-share (pages/page-of (:page-layer app) namespace-id) 0) shown-text-share)
          waited (- now started-at)
          shortest-wait 250
          longest-wait 1200]
      (if (or (and text-ready? (> waited shortest-wait)) (> waited longest-wait))
        (do (swap! (:frame app) dissoc :arrival)
            (draw-back! app namespace-id))
        (hold-arrival! app arrival)))))

;; Framing when the cloud first appears

(defn first-framing!
  "Unless an arrival, a restored camera, or the viewer has already chosen
  where to look."
  [app]
  (let [frame @(:frame app)]
    (when (and (not (:framed? frame)) (placement/ready? app) (seq (:visuals frame)) (seq (placement/targets app)))
      (placement/presettle! app)
      (swap! (:frame app) assoc :framed? true)
      (when-not (or (:arrival frame) (:restored-view? frame) (:user-moved? frame))
        (let [center (placement/center app)
              start-farther 1.6]
          (navigation/jump-to! (:controller app) center
                               (* start-farther (camera/fitting-distance app center (placement/extents app))))
          (navigation/update! (:controller app) 0)
          (frame-everything! app 2.2))))))

(defn frame-when-settled!
  "Unless the viewer has moved the camera."
  [app]
  (let [{:keys [framed? settle-framed? user-moved? arrival restored-view?]} @(:frame app)]
    (when (and framed? (not settle-framed?) (placement/settled? app))
      (swap! (:frame app) assoc :settle-framed? true)
      (when-not (or user-moved? arrival restored-view?)
        (frame-everything! app 1.6)))))

(defn refit-later!
  "Once a changed layout has taken shape, unless the viewer goes elsewhere first."
  [app]
  (let [settle-milliseconds 700
        requested-at (js/performance.now)]
    (js/setTimeout (fn []
                     (let [{:keys [lifts last-interaction]} @(:frame app)]
                       (when (and (empty? lifts) (< (or last-interaction 0) requested-at))
                         (frame-everything! app 1.2))))
                   settle-milliseconds)))

;; Lifting pages and folders toward the viewer

(defn- lift-distance
  "Text at most twice the editor's size."
  [app fitting-pixels-per-unit]
  (let [largest-text-share 2]
    (camera/distance-for-pixels-per-unit app (min fitting-pixels-per-unit
                                                  (* largest-text-share (camera/reading-pixels app))))))

(defn- pivot-on-lift!
  "Orbiting then circles the lifted object. The first lift remembers the
  old distance."
  [app distance]
  (let [controller (:controller app)]
    (when-not (:pivot-distance @(:frame app))
      (swap! (:frame app) assoc :pivot-distance (navigation/distance controller)))
    (navigation/retarget-along-view! controller distance)))

(defn- restore-pivot! [app]
  (let [{:keys [lifts pivot-distance]} @(:frame app)]
    (when (and pivot-distance (empty? lifts))
      (navigation/retarget-along-view! (:controller app) pivot-distance)
      (swap! (:frame app) dissoc :pivot-distance))))

(defn lift-page!
  "To the middle of the view, or of its open part for a page side by side,
  which needs the room."
  [app id]
  (when-let [{:keys [geometry line-rows]} (get-in @(:frame app) [:visuals id])]
    (let [{:keys [width height]} geometry
          distance (lift-distance app (if line-rows
                                        (camera/open-fitting-pixels-per-unit app width height)
                                        (camera/fitting-pixels-per-unit app width height)))
          middle (camera/point-ahead app distance)
          {:keys [right]} (camera/basis app)]
      (swap! (:frame app) assoc-in [:lifts :page]
             {:id id
              :destination (if line-rows
                             (camera/shifted middle right (- (camera/panel-shift app distance)))
                             middle)})
      (pivot-on-lift! app distance))))

(defn- side-span
  "[left right] of the open view beside the model, on its roomier side, or
  half of the view when it leaves little."
  [app window-id]
  (let [[open-left open-right] (camera/open-span app)
        [model-left model-right] (or (models/screen-span (:models app) app window-id) [open-right open-right])
        margin 20
        open-width (- open-right open-left)
        least-share 0.35
        before [(+ open-left margin) (- (min open-right model-left) margin)]
        after [(+ (max open-left model-right) margin) (- open-right margin)]
        width (fn [[left right]] (- right left))
        roomier (if (>= (width before) (width after)) before after)]
    (if (>= (width roomier) (* least-share open-width))
      roomier
      [(+ open-left margin) (+ open-left (* 0.5 open-width))])))

(defn lift-beside!
  "Brings a page up beside a model, filling the side, with the line in the
  middle when the page is taller than the view."
  [app {:keys [namespace-id path line window-id]}]
  (when-let [{:keys [geometry] :as visual} (get-in @(:frame app) [:visuals namespace-id])]
    (let [[left right] (side-span app window-id)
          [open-left open-right] (camera/open-span app)
          {view-width :width view-height :height} (camera/viewport app)
          reading (camera/reading-pixels app)
          smallest-text-share 0.55
          pixels-per-unit (max (* smallest-text-share reading) (min reading (/ (- right left) (:width geometry))))
          distance (camera/distance-for-pixels-per-unit app pixels-per-unit)
          ;; One wider than its side covers some of the model instead of
          ;; leaving the view.
          margin 20
          half-width (* 0.5 pixels-per-unit (:width geometry))
          center-x (-> (* 0.5 (+ left right))
                       (min (- open-right margin half-width))
                       (max (+ open-left margin half-width)))
          [_ line-y] (page/line-point visual path line)
          ;; How far the page can slide and still fill the height.
          spare (max 0 (* 0.5 (- (:height geometry) (/ (* 0.8 view-height) pixels-per-unit))))
          across (/ (- center-x (* 0.5 view-width)) pixels-per-unit)
          {:keys [right up]} (camera/basis app)]
      (swap! (:frame app) assoc-in [:lifts :page]
             {:id namespace-id
              :beside-model? true
              :destination (-> (camera/point-ahead app distance)
                               (camera/shifted right across)
                               (camera/shifted up (max (- spare) (min spare (- line-y)))))})
      (pivot-on-lift! app distance))))

(defn lift-folder! [app directory]
  (when-let [{:keys [radius]} (placement/folder-extent app directory)]
    (let [clearance 1.15
          fitting-pixels-per-unit (camera/fitting-pixels-per-unit app (* 2 radius) (* 2 radius))
          distance (max (* clearance radius) (lift-distance app fitting-pixels-per-unit))]
      (swap! (:frame app) update :lifts #(-> %
                                             (assoc :folder {:path directory :destination (camera/point-ahead app distance)})
                                             (dissoc :page)))
      (pivot-on-lift! app distance))))

(defn- keep-in-reshaped-view!
  "One brought closer and seen whole is fitted again. Else the line stays
  in view, from far enough to see both versions."
  [app {:keys [namespace-id line] :as location}]
  (when-let [{:keys [visual half-height-pixels pixels-per-unit]} (pages/page-of (:page-layer app) namespace-id)]
    (let [{:keys [line-rows] {:keys [column-width]} :geometry} visual
          lifted? (= namespace-id (get-in @(:frame app) [:lifts :page :id]))
          both-fit (/ (camera/open-width app) (+ (* 2 column-width) page/column-gap))
          back-off-seconds 0.5]
      (cond
        (and lifted? (<= (* 2 half-height-pixels) (camera/viewport-height app)))
        (lift-page! app namespace-id)

        (nil? line) nil

        (and line-rows (> pixels-per-unit both-fit) (not (grid/cell-of-page app namespace-id)))
        (flown-to-line! app location (/ both-fit (camera/reading-pixels app)) back-off-seconds)

        :else (reveal-line! app location)))))

(defn keep-in-view!
  "For a page whose columns double or halve, once its text is here."
  [app {:keys [namespace-id] :as location}]
  (let [awaiting-text? (false? (get-in @(:frame app) [:compared namespace-id :text-here?]))]
    (swap! (:frame app) assoc :line-to-keep (when awaiting-text? (merge {:asked-at (js/performance.now)} location)))
    (when-not awaiting-text?
      (keep-in-reshaped-view! app location))))

(defn advance-line-to-keep!
  "Gives up once the viewer moves."
  [app]
  (let [{:keys [line-to-keep last-interaction]} @(:frame app)]
    (when line-to-keep
      (if (> (or last-interaction 0) (:asked-at line-to-keep))
        (swap! (:frame app) dissoc :line-to-keep)
        (keep-in-view! app line-to-keep)))))

(defn set-down!
  "`lift-kind` is :page or :folder."
  [app lift-kind]
  (swap! (:frame app) update :lifts dissoc lift-kind)
  (restore-pivot! app))

(defn set-down-everything! [app]
  (swap! (:frame app) assoc :lifts {})
  (restore-pivot! app))

(defn lifted-ids [app]
  (let [{:keys [lifts directory-visuals]} @(:frame app)]
    (into (set (some-> (get-in lifts [:page :id]) vector))
          (get-in directory-visuals [(get-in lifts [:folder :path]) :member-ids]))))

(defn lift-depth
  "Distance to the lifted page, or nil."
  [app]
  (when-let [destination (get-in @(:frame app) [:lifts :page :destination])]
    (camera/depth-along (:camera app) (:forward (camera/basis app)) destination)))

(defn offset-function
  "(fn [id home]), toward the lift point with a lifted folder, or as moved by hand."
  [app]
  (let [{:keys [lifts visuals carried]} @(:frame app)
        moved-pages (:moved-pages @(:state app))
        {page-lift :page folder-lift :folder} lifts
        folder-center (when folder-lift (:center (placement/folder-extent app (:path folder-lift))))
        difference (fn [[to-x to-y to-z] [from-x from-y from-z]] [(- to-x from-x) (- to-y from-y) (- to-z from-z)])]
    (fn [id position]
      (cond
        (and page-lift (= id (:id page-lift))) (difference (:destination page-lift) position)
        (and folder-lift folder-center (= (get-in visuals [id :directory]) (:path folder-lift)))
        (difference (:destination folder-lift) folder-center)
        (and carried (= id (:id carried))) (:offset carried)
        :else (get moved-pages id [0 0 0])))))
