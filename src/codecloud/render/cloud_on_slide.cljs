(ns codecloud.render.cloud-on-slide
  "The cloud on a slide, drawn where the stylesheet puts .board-view. It has
  a camera of its own, so the cloud is found again as it was left."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.slide-view :as slide-view]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.gestures :as gestures]
            [codecloud.render.labels :as labels]
            [codecloud.render.models :as models]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.placement :as placement]
            ["three" :as three]))

(defn create-view [^js root]
  (let [element (dom/find-in root ".board-view")]
    {:element element
     :own (delay (let [near-plane 0.5
                       far-plane 2000000
                       camera (three/PerspectiveCamera. navigation/field-of-view 1 near-plane far-plane)]
                   {:camera camera
                    :controller (navigation/create-controller camera)
                    :labels (labels/create-labels element)
                    ;; Those of the cloud are the screen's.
                    :grid {:shown (atom {})}
                    :windows {:state (atom {:windows {}})}}))
     ;; :inputs and what is :wanted for them.
     :found (atom nil)
     ;; What the camera went :to, :at which place, and whether the viewer
     ;; has :turned? it since.
     :aimed (atom nil)}))

(defn- wanted
  "As slide-view/wanted has it, asked several times a frame."
  [{:keys [state] {:keys [found]} :cloud-on-slide}]
  (let [{:keys [snapshot visible-ids windows] :as now} @state
        card (choices/card now)]
    (when (:view card)
      (let [inputs [card snapshot visible-ids windows]]
        (when-not (collections/same-values? inputs (:inputs @found))
          (reset! found {:inputs inputs :wanted (slide-view/wanted now)}))
        (:wanted @found)))))

(defn shows? [app]
  (let [{:keys [note] :as now-wanted} (wanted app)]
    (and (some? now-wanted) (nil? note))))

(defn place
  "Where on the screen it is, or nil without one."
  [{:keys [cloud-on-slide] :as app}]
  (when (shows? app)
    (dom/box-of (:element cloud-on-slide))))

(defn on-view
  "`app` as what draws the cloud needs it for the slide, or nil without a
  view. The cloud may have waited, and is drawn as it was then."
  [{:keys [state frame cloud-on-slide] :as app}]
  (when-let [viewport (place app)]
    (let [{:keys [window-id light] :as now-wanted} (wanted app)]
      (merge app
             @(:own cloud-on-slide)
             {:viewport viewport
              :state (atom (slide-view/as-seen (:cloud-waits-since @frame @state) now-wanted))
              :wanted now-wanted
              :lit-parts (mapv (fn [part-name] {:window-id window-id :name part-name}) light)}))))

(defn shown-camera
  "nil without a view."
  [{:keys [cloud-on-slide] :as app}]
  (when (shows? app)
    (:camera @(:own cloud-on-slide))))

(defn moving? [{:keys [cloud-on-slide] :as app}]
  (and (shows? app) (navigation/flying? (:controller @(:own cloud-on-slide)))))

;; Where the camera goes

(defn- seen-from
  "`room` is how many times as far away to stay as makes `extents` fill the
  view, with those of `middle` in its middle."
  [view-app middle extents room]
  (let [center (placement/center view-app middle)]
    {:center center :distance (* room (camera/fitting-distance view-app center extents))}))

(defn- page-extents
  "Of one page, also where the viewer has moved it."
  [{:keys [state] :as view-app} page-id]
  (let [offset (get (:moved-pages @state) page-id [0 0 0])]
    (map #(update % :position (partial mapv +) offset) (placement/extents view-app #{page-id}))))

(defn- goal
  "The :center and :distance to see what the slide shows from, and the
  :missing parts among those it names. nil while it isn't there yet."
  [{:keys [wanted] :as view-app}]
  (let [{:keys [window-id show page-ids lit-id]} wanted
        around-all 1.12
        around-parts 1.8
        ;; Pages it is tied to can be all over a large cloud.
        most-around-page 3.5]
    (if window-id
      (when-let [{:keys [extents missing]} (models/part-extents (:models view-app) window-id show)]
        (assoc (seen-from view-app extents extents (if (= (count missing) (count show)) around-all around-parts))
               :missing missing))
      (let [extents (seq (placement/extents view-app page-ids))
            lit-page (when lit-id (seq (page-extents view-app lit-id)))]
        (cond
          lit-page (min-key :distance
                            (seen-from view-app lit-page extents around-all)
                            (seen-from view-app lit-page lit-page most-around-page))
          extents (seen-from view-app extents extents around-all))))))

(defn- note-for [{:keys [window-id]} {:keys [missing] :as found-goal}]
  (cond
    (seq missing) (str "The model has no part called " (string/join ", " missing) ".")
    (and window-id (nil? found-goal)) "The model is still being built."
    :else ""))

(defn- moved? [{:keys [center distance]} after]
  (let [;; Of the distance.
        noticeable 0.01]
    (some #(> (abs %) (* noticeable distance))
          (cons (- distance (:distance after)) (map - center (:center after))))))

(defn- show-note! [{:keys [element]} note nothing-else?]
  (dom/set-text! (dom/find-in element ".view-note") note)
  (dom/toggle-class! element "is-empty" nothing-else?))

(defn aim!
  "Goes to what the slide shows, by flight from a slide that showed the
  cloud too, and stays with it as the layout settles until the viewer turns
  the view."
  [{:keys [wanted viewport controller cloud-on-slide ^js camera] :as view-app} elapsed]
  (let [{:keys [aimed]} cloud-on-slide
        {:keys [to at turned?]} @aimed
        aspect (/ (:width viewport) (:height viewport))
        flight-seconds 1.2]
    (when (not= aspect (.-aspect camera))
      (set! (.-aspect camera) aspect)
      (.updateProjectionMatrix camera))
    (navigation/update! controller elapsed)
    (let [{:keys [center distance] :as now} (goal view-app)]
      (show-note! cloud-on-slide (note-for wanted now) false)
      (when (and now (or (not= to wanted) (and (not turned?) (moved? at now))))
        (if (and to (not= to wanted))
          (navigation/fly-to! controller center distance flight-seconds)
          (navigation/jump-to! controller center distance))
        (navigation/update! controller 0)
        (reset! aimed {:to wanted :at now})))))

(defn forget!
  "While no slide shows the cloud. Says why on one that should."
  [{:keys [cloud-on-slide] :as app}]
  (reset! (:aimed cloud-on-slide) nil)
  (when-let [{:keys [note]} (wanted app)]
    (show-note! cloud-on-slide note true)))

(defn hand-over!
  "The cloud's camera takes the slide's place."
  [{:keys [controller cloud-on-slide] :as app}]
  (when @(:aimed cloud-on-slide)
    (let [{slide-controller :controller} @(:own cloud-on-slide)]
      (navigation/jump-to! controller (navigation/target-position slide-controller) (navigation/distance slide-controller))
      (.copy ^js (:spherical controller) (:spherical slide-controller))
      (navigation/update! controller 0)
      (swap! (:frame app) assoc :user-moved? true :last-interaction (js/performance.now)))))

(defn render-in-place!
  "`draw!` draws where the view is on the screen."
  [{:keys [^js renderer viewport]} screen draw!]
  (let [{:keys [left top width height]} viewport
        bottom (- (:height screen) top height)]
    (.setViewport renderer left bottom width height)
    (.setScissor renderer left bottom width height)
    (.setScissorTest renderer true)
    (draw!)
    (.setScissorTest renderer false)
    (.setViewport renderer 0 0 (:width screen) (:height screen))))

;; Turning it

(defn attach!
  "A drag turns the view, the wheel goes nearer, and a double click goes
  back to what the slide shows."
  [{:keys [cloud-on-slide] :as app}]
  (let [{:keys [^js element own aimed]} cloud-on-slide
        zoom-per-pixel 1.0015
        controller #(:controller @own)
        ;; A pointer that moved brings the next frame.
        turn! (fn [event change]
                (when @aimed
                  (swap! aimed change)
                  (gestures/update-pointer! app event)))
        start-turning! (fn [^js event]
                         (let [so-far (volatile! [0 0])]
                           (dom/follow-drag! event
                                             (fn [across down]
                                               (let [[across-before down-before] @so-far]
                                                 (vreset! so-far [across down])
                                                 (navigation/orbit! (controller) (- across across-before) (- down down-before)
                                                                    (.-clientHeight element))
                                                 (turn! event #(assoc % :turned? true))))
                                             #(navigation/release-drag! (controller) true))))]
    (.addEventListener element "pointerdown" (fn [^js event] (when (zero? (.-button event)) (start-turning! event))))
    (.addEventListener element "wheel"
                       (fn [^js event]
                         (.preventDefault event)
                         (navigation/zoom-about! (controller) (navigation/target-position (controller))
                                                 (js/Math.pow zoom-per-pixel (gestures/wheel-pixels event)))
                         (turn! event #(assoc % :turned? true)))
                       #js {:passive false})
    (.addEventListener element "dblclick" (fn [event] (turn! event #(assoc % :to :elsewhere))))))
