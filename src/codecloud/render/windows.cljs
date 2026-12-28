(ns codecloud.render.windows
  "Windows beside the cloud: live elements below the canvas, seen through
  holes it leaves, so nearer pages still cover them. They always face the
  screen, since 3D transforms trouble the frames inside. In a grid cell a
  window lies over the body."
  (:require ["three" :as three]
            [codecloud.presentation.markdown :as markdown]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.grid :as grid]
            [codecloud.render.icons :as icons]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pdf-view :as pdf-view]
            [codecloud.render.placement :as placement]
            [codecloud.render.planes :as planes]))

;; Taking the pointer

(defn- pass-pointer! [{:keys [^js canvas]} through?]
  (set! (.. canvas -style -pointerEvents) (if through? "none" "")))

(defn- active-window [{:keys [state]}]
  (let [{:keys [windows active]} @state]
    (get windows active)))

(defn deactivate!
  "Gives the pointer back to the cloud."
  [{:keys [state] :as layer}]
  (when-let [{:keys [element]} (active-window layer)]
    (dom/toggle-class! element "is-active" false))
  (swap! state assoc :active nil)
  (pass-pointer! layer false))

(defn activate!
  "Takes the pointer until it moves off the window."
  [{:keys [state] :as layer} window-id]
  (when-let [{:keys [element]} (get-in @state [:windows window-id])]
    (when (not= window-id (:active @state))
      (deactivate! layer)
      (swap! state assoc :active window-id)
      (dom/toggle-class! element "is-active" true))
    (pass-pointer! layer true)))

(defn- follow-pointer-away!
  "The canvas only hears moves while no window has the pointer."
  [{:keys [state ^js canvas] :as layer}]
  (.addEventListener js/document "pointermove"
                     (fn [^js event]
                       (when-let [{:keys [^js element]} (active-window layer)]
                         (when (and (nil? (:drag @state))
                                    (not (identical? canvas (.-target event)))
                                    (not (.contains element (.-target event))))
                           (deactivate! layer))))))

(defn create-layer
  "Elements go in `container` below `canvas`, holes in `scene`."
  [^js container ^js scene ^js canvas dispatch]
  (let [^js root (dom/element [:div.window-layer])
        layer {:root root
               :scene scene
               :canvas canvas
               :dispatch dispatch
               :state (atom {:app nil :windows {} :active nil :drag nil :homes nil :pending-flight nil})}]
    (.insertBefore container root canvas)
    (follow-pointer-away! layer)
    layer))

;; Moving a window by its bar

(defn- world-per-pixel-at [app position]
  (let [{:keys [^js forward]} (camera/basis app)
        depth (max 1 (camera/depth-along (:camera app) forward position))]
    (/ 1 (zoom/pixels-per-unit depth navigation/field-of-view (camera/viewport-height app)))))

(defn- dragged-offset [app {:keys [start offset position]} x y]
  (let [{:keys [^js right ^js up]} (camera/basis app)
        [start-x start-y] start
        span (world-per-pixel-at app position)
        across (* span (- x start-x))
        rise (* span (- start-y y))]
    (mapv + (or offset [0 0 0])
          [(+ (* across (.-x right)) (* rise (.-x up)))
           (+ (* across (.-y right)) (* rise (.-y up)))
           (+ (* across (.-z right)) (* rise (.-z up)))])))

(defn- follow-bar-drags! [{:keys [state dispatch]} window-id ^js bar]
  (.addEventListener bar "pointerdown"
                     (fn [^js event]
                       (let [{:keys [pinned? position offset]} (get-in @state [:windows window-id])
                             [start-x start-y :as start] [(.-clientX event) (.-clientY event)]]
                         (when (and (zero? (.-button event)) (not pinned?) position
                                    (not (.closest (.-target event) "button, input, form")))
                           (swap! state assoc :drag {:id window-id :start start :offset offset :position position})
                           (dom/follow-drag! event
                                             (fn [dx dy]
                                               (let [{:keys [app drag]} @state]
                                                 (swap! state assoc-in [:drag :moved-to]
                                                        (dragged-offset app drag (+ start-x dx) (+ start-y dy)))))
                                             (fn []
                                               (let [{:keys [moved-to]} (:drag @state)]
                                                 (swap! state assoc :drag nil)
                                                 (when moved-to
                                                   (dispatch [:move-window window-id moved-to]))))))))))

;; Elements

(defn- kind-icon [kind]
  (case kind
    (:web :html) icons/web
    :image icons/image
    icons/document))

(defn- window-element [dispatch {:keys [id kind]}]
  (dom/element
   [:div.cloud-window {:data-window id :data-kind (name kind)}
    [:header.window-bar
     [:span.window-icon (kind-icon kind)]
     (if (= :web kind)
       [:form.window-address-form {:on-submit (fn [^js event]
                                                (.preventDefault event)
                                                (dispatch [:set-window-address id (.-value (.querySelector (.-currentTarget event) "input"))]))}
        [:input.window-address {:type "text" :spellcheck "false" :autocomplete "off" :aria-label "Web address"}]]
       [:span.window-title ""])
     [:button.window-button {:type "button" :title "Reload" :aria-label "Reload" :on-click #(dispatch [:reload-window id])}
      icons/reload]
     [:button.window-button {:type "button" :title "Pin to the grid" :aria-label "Pin to the grid"
                             :on-click #(dispatch [:pin {:kind :window :id id}])}
      icons/grid]
     [:button.window-button {:type "button" :title (if (= :web kind) "Open in the browser" "Open in VS Code")
                             :aria-label (if (= :web kind) "Open in the browser" "Open in VS Code")
                             :on-click #(dispatch [:reveal-window id])}
      icons/open-file]
     [:button.window-button {:type "button" :title "Close" :aria-label "Close" :on-click #(dispatch [:close-window id])}
      icons/close]]
    [:div.window-body [:p.window-message "Loading"]]]))

(defn- hole-mesh
  "Writes clear pixels wherever it is the nearest thing."
  []
  (let [^js mesh (three/Mesh. planes/unit-plane (three/MeshBasicMaterial. #js {:color 0x000000
                                                                                :transparent true
                                                                                :opacity 0
                                                                                :blending three/NoBlending
                                                                                :depthWrite false}))]
    (set! (.-renderOrder mesh) 2)
    (set! (.-frustumCulled mesh) false)
    mesh))

(defn- follow-cell-zoom!
  "A web page's frame keeps the wheel to itself."
  [{:keys [state]} window-id ^js element]
  (.addEventListener element "wheel"
                     (fn [^js event]
                       (when (or (.-ctrlKey event) (.-metaKey event))
                         (let [{:keys [app]} @state]
                           (when-let [{:keys [index]} (grid/cell-of-window app window-id)]
                             (.preventDefault event)
                             (.stopPropagation event)
                             (grid/wheel-zoom! (:grid app) index event)))))
                     #js {:passive false}))

(defn- add-window! [{:keys [state ^js root ^js scene dispatch] :as layer} {:keys [id] :as window}]
  (let [^js element (window-element dispatch window)
        hole (hole-mesh)]
    (follow-bar-drags! layer id (dom/find-in element ".window-bar"))
    (follow-cell-zoom! layer id element)
    (.appendChild root element)
    (.add scene hole)
    (swap! state assoc-in [:windows id] (assoc window :element element :hole hole))))

(defn- remove-window! [{:keys [state ^js scene] :as layer} window-id]
  (when-let [{:keys [^js hole ^js element]} (get-in @state [:windows window-id])]
    (when (= window-id (:active @state)) (deactivate! layer))
    (some-> (dom/find-in element ".window-body") .-pdfDocument .destroy)
    (.remove element)
    (.remove scene hole)
    (.dispose ^js (.-material hole))
    (swap! state update :windows dissoc window-id)))

;; Content

(defn- image-source
  "(fn [address]), relative ones placed by `base-url`."
  [base-url]
  (fn [address]
    (try
      (.-href (js/URL. address (js/URL. (str base-url "/") (.-href js/location))))
      (catch :default _error nil))))

(defn- show-image! [^js body address title]
  (-> (js/fetch address #js {:cache "no-store"})
      (.then (fn [^js response]
               (if (.-ok response)
                 (.blob response)
                 (throw (js/Error. (str "The image could not be read (" (.-status response) ")"))))))
      (.then (fn [blob]
               (let [^js image (or (dom/find-in body "img")
                                   (let [built (dom/element [:img.window-image {:alt title}])]
                                     (dom/replace-children! body built)
                                     built))
                     blob-address (js/URL.createObjectURL blob)]
                 (some-> (.-blobAddress image) js/URL.revokeObjectURL)
                 (set! (.-blobAddress image) blob-address)
                 (set! (.-src image) blob-address))))
      (.catch (fn [error] (dom/replace-children! body [:p.window-message (or (.-message error) (str error))])))))

(defn- frame-in [^js body title]
  (or (dom/find-in body "iframe")
      (let [built (dom/element [:iframe.window-frame {:title title :allow "clipboard-read; clipboard-write; fullscreen"}])]
        (dom/replace-children! body built)
        built)))

(defn- show-preview!
  "Loads once, then takes new content in place. A change while loading waits."
  [^js body title {:keys [url html body-class]}]
  (let [^js frame (frame-in body title)
        latest #js {:type "codecloud-preview" :html html :bodyClass body-class}
        post-latest! #(some-> (.-contentWindow frame) (.postMessage (.-previewLatest frame) (.-origin (js/URL. url))))]
    (set! (.-previewLatest frame) latest)
    (if (= url (.-previewAddress frame))
      (post-latest!)
      (do (set! (.-previewAddress frame) url)
          (set! (.-onload frame) (fn [] (when-not (identical? latest (.-previewLatest frame)) (post-latest!))))
          (set! (.-src frame) url)))))

(defn- show-markdown!
  "For when VS Code couldn't render it."
  [^js body text base-url]
  (let [scroll (.-scrollTop body)]
    (dom/replace-children! body (into [:article.window-markdown]
                                      (markdown/hiccup (or text "") {:document? true
                                                                     :image-source (image-source base-url)})))
    (set! (.-scrollTop body) scroll)))

(defn- show-content! [{:keys [^js element kind] :as window} {:keys [url text base-url error waiting] :as content}]
  (let [^js body (dom/find-in element ".window-body")
        title (windows-state/window-title window)]
    (cond
      (or error waiting) (dom/replace-children! body [:p.window-message (or error waiting)])
      (contains? #{:web :html} kind) (set! (.-src ^js (frame-in body title)) url)
      (and (contains? #{:markdown :notebook} kind) url) (show-preview! body title content)
      (= :markdown kind) (show-markdown! body text base-url)
      (= :pdf kind) (pdf-view/show! body url)
      (= :image kind) (show-image! body url title))))

(defn- sync-windows! [{:keys [state] :as layer} {window-states :windows contents :window-contents}]
  (let [wanted (into {} (map (juxt :id identity)) window-states)]
    (doseq [window-id (keys (:windows @state))
            :when (not (contains? wanted window-id))]
      (remove-window! layer window-id))
    (doseq [{:keys [id] :as window} window-states]
      (if-let [existing (get-in @state [:windows id])]
        (when (not= (select-keys existing [:source :offset]) (select-keys window [:source :offset]))
          (swap! state update-in [:windows id] merge (select-keys window [:source :offset])))
        (add-window! layer window))
      (let [{:keys [shown-content element] :as entry} (get-in @state [:windows id])
            content (get contents id)]
        (when (and content (not= content shown-content))
          (swap! state assoc-in [:windows id :shown-content] content)
          (show-content! entry content))
        (if (= :web (:kind window))
          (let [^js address (dom/find-in element ".window-address")]
            (when (and (not= address (.-activeElement js/document)) (not= (.-value address) (:source window)))
              (set! (.-value address) (:source window))))
          (dom/set-text! (dom/find-in element ".window-title") (windows-state/window-title window)))))))

;; Places

(defn- cloud-box [app]
  (let [extents (placement/extents app)]
    (if (empty? extents)
      [[0 0 0] [0 0 0]]
      (reduce (fn [[[least-x least-y least-z] [most-x most-y most-z]] {[x y z] :position :keys [width height]}]
                (let [half-width (* 0.5 width)
                      half-height (* 0.5 height)]
                  [[(min least-x (- x half-width)) (min least-y (- y half-height)) (min least-z (- z half-width))]
                   [(max most-x (+ x half-width)) (max most-y (+ y half-height)) (max most-z (+ z half-width))]]))
              [[##Inf ##Inf ##Inf] [##-Inf ##-Inf ##-Inf]]
              extents))))

(defn- window-homes
  "Worked out twice a second as the cloud settles."
  [{:keys [state]} app windows now]
  (let [{:keys [at positions for-windows]} (:homes @state)
        window-keys (mapv (juxt :id :kind) windows)
        refresh-milliseconds 500
        ;; World units before the first window and between windows.
        gap 40]
    (if (and at (< (- now at) refresh-milliseconds) (= window-keys for-windows))
      positions
      (let [computed (windows-state/home-positions windows (cloud-box app) (/ 1 (camera/reading-pixels app)) gap)]
        (swap! state assoc :homes {:at now :positions computed :for-windows window-keys})
        computed))))

(defn- place-hole! [{:keys [^js hole kind]} position ^js camera units-per-pixel]
  (let [[width height] (get windows-state/window-sizes kind)
        [x y z] position]
    (set! (.-visible hole) true)
    (.set (.-position hole) x y z)
    (.copy (.-quaternion hole) (.-quaternion camera))
    (.set (.-scale hole) (* width units-per-pixel) (* height units-per-pixel) 1)))

(defn- drawn-scale
  "Screen pixels for each of the window's own."
  [app depth]
  (/ (zoom/pixels-per-unit depth navigation/field-of-view (camera/viewport-height app))
     (camera/reading-pixels app)))

(defn- frame-in-cloud
  "Top left corner and scale, or nil behind the camera."
  [app position kind]
  (let [{:keys [^js forward]} (camera/basis app)
        depth (camera/depth-along (:camera app) forward position)]
    (when (pos? depth)
      (let [[width height] (get windows-state/window-sizes kind)
            scale (drawn-scale app depth)
            [center-x center-y] (camera/screen-point app position)]
        {:left (- center-x (* 0.5 scale width)) :top (- center-y (* 0.5 scale height))
         :width width :height height :scale scale :depth depth}))))

(defn- frame-in-cell
  "Laid out smaller and drawn larger by `zoom`."
  [{:keys [left top width height]} zoom]
  (let [zoom (or zoom 1)]
    {:left left :top top :width (/ width zoom) :height (/ height zoom) :scale zoom :depth 0}))

(defn- unshrunk
  "Lays the page out at the size it shows, since Chromium in VS Code loses
  drags under a shrinking transform."
  [{:keys [width height scale] :as frame}]
  (if (< scale 1)
    (assoc frame :width (* scale width) :height (* scale height) :scale 1)
    frame))

(defn- world-size
  "[width height]."
  [app kind]
  (let [units-per-pixel (/ 1 (camera/reading-pixels app))]
    (mapv #(* units-per-pixel %) (get windows-state/window-sizes kind))))

(defn- fly-now!
  "Up to one CSS pixel to a pixel. False when the window has no place yet."
  [{:keys [state]} app window-id]
  (boolean
   (when-let [{:keys [position kind]} (get-in @state [:windows window-id])]
     (when position
       (let [[width height] (world-size app kind)
             pixels-per-unit (min (camera/reading-pixels app) (camera/open-fitting-pixels-per-unit app width height))
             distance (camera/distance-for-pixels-per-unit app pixels-per-unit)
             {:keys [right]} (camera/basis app)]
         (navigation/fly-to! (:controller app) (camera/shifted position right (camera/panel-shift app distance)) distance 1.0)
         true)))))

(defn fly-to!
  "Waits for a window without a place."
  [layer app window-id]
  (when-not (fly-now! layer app window-id)
    (swap! (:state layer) assoc :pending-flight window-id)))

(defn update-windows!
  "Also starts a waiting flight."
  [{layer-state :state :as layer} app state now]
  (sync-windows! layer state)
  (let [home-of (window-homes layer app (:windows state) now)
        {:keys [windows drag pending-flight]} @layer-state
        units-per-pixel (/ 1 (camera/reading-pixels app))
        ^js camera (:camera app)]
    (doseq [[window-id {:keys [offset element] :as entry}] windows]
      (let [cell (grid/cell-of-window app window-id)
            hidden? (and (nil? cell) (:hidden? (windows-state/window-of state window-id)))
            dragged (when (= window-id (:id drag)) (:moved-to drag))
            home (get home-of window-id)
            position (when (and home (not hidden?)) (mapv + home (or dragged offset [0 0 0])))
            placement (cond
                        cell {:cell (:body cell) :zoom (:zoom cell)}
                        position {:position position})]
        (dom/toggle-class! element "is-pinned" (some? cell))
        (dom/toggle-class! element "is-hidden" hidden?)
        (swap! layer-state update-in [:windows window-id] assoc :position position :pinned? (some? cell) :placement placement)
        (if (and position (nil? cell))
          (place-hole! entry position camera units-per-pixel)
          (set! (.-visible ^js (:hole entry)) false))))
    (when (and pending-flight
               (or (fly-now! layer app pending-flight) (not (contains? windows pending-flight))))
      (swap! layer-state assoc :pending-flight nil))))

(defn extents
  "[{:position :width :height}] of windows in the cloud."
  [{:keys [state]} app]
  (keep (fn [[_window-id {:keys [position kind pinned?]}]]
          (when (and position (not pinned?))
            (let [[width height] (world-size app kind)]
              {:position position :width width :height height})))
        (:windows @state)))

(defn hole-depths
  "For drawing pages in order."
  [{:keys [state]} app]
  (let [{:keys [^js forward]} (camera/basis app)]
    (into []
          (keep (fn [{:keys [position ^js hole]}]
                  (when (.-visible hole)
                    (camera/depth-along (:camera app) forward position))))
          (vals (:windows @state)))))

(defn label-candidates
  "For windows too far away to read their bars."
  [{:keys [state]} app]
  (let [{:keys [^js forward]} (camera/basis app)
        ^js camera (:camera app)
        readable-bar-pixels 24
        bar-pixels 40
        label-gap 3]
    (for [[window-id {:keys [position kind pinned?] :as window}] (:windows @state)
          :when (and position (not pinned?))
          :let [depth (camera/depth-along camera forward position)]
          :when (pos? depth)
          :let [scale (drawn-scale app depth)
                [x y] (camera/screen-point app position)
                half-height (* 0.5 scale (second (get windows-state/window-sizes kind)))]
          :when (< (* scale bar-pixels) readable-bar-pixels)]
      {:label {:key [:window window-id]
               :kind :page
               :prefix ""
               :leaf (windows-state/window-label window)
               :classes {}}
       :x x
       :y (- y half-height label-gap)
       :depth depth
       :priority 1})))

(defn hit
  "{:kind :window :id :distance}, or nil."
  [{:keys [state]} ^js raycaster]
  (let [hole-ids (into {} (keep (fn [[window-id {:keys [^js hole]}]] (when (.-visible hole) [hole window-id])))
                       (:windows @state))]
    (when (seq hole-ids)
      (when-let [^js found (first (array-seq (.intersectObjects raycaster (into-array (keys hole-ids)) false)))]
        {:kind :window :id (get hole-ids (.-object found)) :distance (.-distance found)}))))

(defn render!
  "Changes a style only when its place changed."
  [{:keys [state]} app]
  (doseq [[window-id {:keys [^js element kind shown-style] {:keys [cell zoom position]} :placement}] (:windows @state)]
    (let [frame (cond-> (cond
                          cell (frame-in-cell cell zoom)
                          position (frame-in-cloud app position kind))
                  (= window-id (:active @state)) (some-> unshrunk))
          style (when-let [{:keys [left top width height scale depth]} frame]
                  [(str width "px") (str height "px")
                   (str "translate(" left "px, " top "px) scale(" scale ")")
                   (str (- (js/Math.round depth)))])]
      (when (not= style shown-style)
        (swap! state assoc-in [:windows window-id :shown-style] style)
        (let [^js element-style (.-style element)]
          (if-let [[width height transform stacking] style]
            (do (set! (.-width element-style) width)
                (set! (.-height element-style) height)
                (set! (.-transform element-style) transform)
                (set! (.-zIndex element-style) stacking)
                (set! (.-visibility element-style) ""))
            (set! (.-visibility element-style) "hidden")))))))
