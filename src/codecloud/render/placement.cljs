(ns codecloud.render.placement
  "Where every page belongs, by a force simulation or a ranked wall, and
  the spacing. The frame holds :placement, :spacing, and :targets."
  (:require [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.easing :as easing]
            [codecloud.presentation.layout :as layout]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.scene :as scene]
            [codecloud.render.camera :as camera]
            [codecloud.render.folders :as folders]
            [codecloud.render.navigation :as navigation]))

(defn- add [first-vector second-vector] (mapv + first-vector second-vector))

(defn- subtract [from-vector taken-vector] (mapv - from-vector taken-vector))

(defn- scale-by [factor vector-value] (mapv #(* factor %) vector-value))

(defn- average [points]
  (if (seq points)
    (scale-by (/ 1 (count points)) (reduce add [0 0 0] points))
    [0 0 0]))

;; Layout positions

(defn- layout-positions
  "{id [x y z]} before spacing."
  [app]
  (let [{:keys [simulation wall-positions]} (:placement @(:frame app))]
    (cond
      simulation (layout/positions simulation)
      wall-positions wall-positions
      :else {})))

(defn- page-positions [app]
  (let [positions (layout-positions app)]
    (into positions
          (keep (fn [[id root]] (when-let [position (get positions root)] [id position])))
          (get-in @(:frame app) [:placement :pair-roots]))))

(defn- wall-positions
  "On the plane through `center` that faces the camera."
  [slots center app]
  (let [{:keys [right up]} (camera/basis app)
        right-vector (camera/vector-of right)
        up-vector (camera/vector-of up)]
    (into {}
          (map (fn [[id [x y]]] [id (add center (add (scale-by x right-vector) (scale-by y up-vector)))]))
          slots)))

(defn- shown-pages
  "The visuals to place, with paired pages as one, and their nodes and links."
  [visuals snapshot edge-bases]
  (let [placed (pairing/layout-visuals visuals)]
    {:visuals visuals
     :snapshot snapshot
     :placed placed
     :nodes (scene/layout-nodes placed)
     :edges (pairing/placed-links (scene/layout-links edge-bases) visuals)}))

(defn- simulation-shape
  "A new simulation starts when this changes."
  [arrangement-key nodes edges]
  [arrangement-key (into #{} (map #(dissoc % :radius)) nodes) (set edges)])

(defn- start-placement
  "Pages start where they stand."
  [app arrangement-key {:keys [visuals snapshot placed nodes edges]} previous-positions changed-arrangement?]
  (let [{:keys [kind slots links options folder-plan]} (arrangement/layout-request arrangement-key snapshot placed
                                                                                    edges scene/layout-radius)]
    (if (= :slots kind)
      {:arrangement arrangement-key
       :wall-positions (wall-positions slots (average (vals previous-positions)) app)}
      (let [restart-alpha 0.9]
        {:arrangement arrangement-key
         :folder-plan folder-plan
         :pair-roots (pairing/pair-roots visuals)
         :shape (simulation-shape arrangement-key nodes edges)
         :simulation (layout/create-simulation nodes
                                               links
                                               previous-positions
                                               (cond-> options
                                                 changed-arrangement? (assoc :alpha restart-alpha)))}))))

(defn- kept-placement
  "Only makes room for pages that grew."
  [placement arrangement-key {:keys [visuals snapshot placed nodes edges]}]
  (let [simulation (:simulation placement)
        kept (assoc placement :pair-roots (pairing/pair-roots visuals))]
    (if (> (layout/growth simulation nodes) layout/noticed-growth)
      (let [{:keys [options folder-plan]} (arrangement/layout-request arrangement-key snapshot placed edges
                                                                      scene/layout-radius)]
        (layout/reshape! simulation nodes (:anchors options))
        (assoc kept :folder-plan folder-plan))
      (do (layout/reshape! simulation nodes {})
          kept))))

(defn sync!
  "`rebuild` :always starts over. :new-snapshot does when pages, folders,
  or links changed."
  [app {:keys [visuals previous-visuals snapshot edge-bases arrangement-key rebuild]}]
  (let [{:keys [placement]} @(:frame app)
        changed-arrangement? (not= arrangement-key (:arrangement placement))]
    (if (or rebuild changed-arrangement? (nil? placement))
      (let [shown (shown-pages visuals snapshot edge-bases)
            same-shape? (and (= :new-snapshot rebuild)
                             (:simulation placement)
                             (= (:shape placement) (simulation-shape arrangement-key (:nodes shown) (:edges shown))))]
        (swap! (:frame app) assoc :placement
               (if same-shape?
                 (kept-placement placement arrangement-key shown)
                 (start-placement app arrangement-key shown (layout-positions app)
                                  (and placement changed-arrangement?)))))
      (let [previous-placed (pairing/layout-visuals previous-visuals)
            resized (filter (fn [[id visual]]
                              (not= (get-in visual [:geometry :radius]) (get-in previous-placed [id :geometry :radius])))
                            (pairing/layout-visuals visuals))]
        (when (seq resized)
          (if-let [simulation (:simulation placement)]
            (let [resize-alpha 0.2]
              (doseq [[id visual] resized]
                (layout/set-radius! simulation id (scene/layout-radius (:geometry visual))))
              (layout/reheat! simulation resize-alpha))
            (swap! (:frame app) assoc :placement
                   (start-placement app arrangement-key (shown-pages visuals snapshot edge-bases)
                                    (layout-positions app) false))))))))

(defn settled? [app]
  (if-let [simulation (get-in @(:frame app) [:placement :simulation])]
    (not (layout/moving? simulation))
    true))

(defn ready? [app]
  (some? (:placement @(:frame app))))

(defn current-layout
  "Another one each time the pages are laid out anew."
  [app]
  (:placement @(:frame app)))

;; Spacing

(defn- spacing [app]
  (:spacing @(:frame app) {:scale 1.0 :offset [0 0 0]}))

(defn- to-world
  "With the spacing."
  [app raw-position]
  (let [{:keys [scale offset]} (spacing app)]
    (add (scale-by scale raw-position) offset)))

(defn aim-spacing!
  "Eases, keeping the pivot in place."
  [app target-scale]
  (let [{:keys [scale offset] :as current} (spacing app)
        anchor-world (navigation/target-position (:controller app))]
    (swap! (:frame app) assoc :spacing
           (if (ready? app)
             (assoc current
                    :target target-scale
                    :anchor-world anchor-world
                    :anchor-layout (scale-by (/ 1 scale) (subtract anchor-world offset)))
             {:scale target-scale :offset offset :target target-scale}))))

(defn- ease-spacing! [app elapsed]
  (let [{:keys [scale target anchor-world anchor-layout] :as current} (spacing app)
        rate 5.0]
    (when (and target anchor-layout (not= target scale))
      (let [next-scale (easing/approach scale target rate elapsed)]
        (swap! (:frame app) assoc :spacing
               (assoc current
                      :scale next-scale
                      :offset (subtract anchor-world (scale-by next-scale anchor-layout))))))))

(defn spacing-moving? [app]
  (let [{:keys [scale target]} (spacing app)]
    (and target (not= target scale))))

;; Each frame

(defn- refresh-targets! [app]
  (let [{:keys [placement] frame-spacing :spacing} @(:frame app)]
    (swap! (:frame app) assoc
           :targets (update-vals (page-positions app) #(to-world app %))
           :targets-for [placement frame-spacing])))

(defn presettle!
  "Runs the layout ahead for a moment, so the cloud opens near its final
  shape and flights head for the right place."
  [app]
  (let [{:keys [placement]} @(:frame app)]
    (when-let [simulation (:simulation placement)]
      (let [budget-milliseconds 220
            step-limit 400
            started (js/performance.now)]
        (loop [steps 0]
          (when (and (layout/moving? simulation)
                     (< (- (js/performance.now) started) budget-milliseconds)
                     (< steps step-limit))
            (layout/step! simulation)
            (recur (inc steps))))))
    (when placement
      (refresh-targets! app))))

(defn advance!
  "Steps the layout and the spacing."
  [app elapsed]
  (let [{:keys [placement]} @(:frame app)
        simulation (:simulation placement)
        layout-moving? (and simulation (layout/moving? simulation))]
    ;; Steps go by time and not by frame, so a large cloud settles as soon as
    ;; a small one.
    (when layout-moving?
      (let [steps-per-second 120
            most-steps-per-frame 8
            steps (max 1 (min most-steps-per-frame (js/Math.round (* steps-per-second elapsed))))]
        (dotimes [_ steps] (layout/step! simulation))))
    (ease-spacing! app elapsed)
    (let [{:keys [targets-for] frame-spacing :spacing} @(:frame app)
          [placed-for spaced-for] targets-for]
      (when (or layout-moving? (not (identical? placement placed-for)) (not (identical? frame-spacing spaced-for)))
        (refresh-targets! app)))))

(defn targets
  "{id [x y z]}, a row of paired pages at one point. See `target-of`."
  [app]
  (:targets @(:frame app) {}))

(defn anchor-of [app id]
  (get (targets app) id))

(defn- row-placer
  "(fn [anchor shift]). The shift follows the camera's axes."
  [app]
  (let [{:keys [right up]} (camera/basis app)
        right-vector (camera/vector-of right)
        up-vector (camera/vector-of up)]
    (fn [anchor shift]
      (if-let [[local-x local-y] shift]
        (add anchor (add (scale-by local-x right-vector) (scale-by local-y up-vector)))
        anchor))))

(defn target-of [app id]
  (when-let [anchor (anchor-of app id)]
    ((row-placer app) anchor (get-in @(:frame app) [:visuals id :pair-shift]))))

(defn extents
  "[{:position :width :height}] where the pages belong, or those of
  `page-ids`."
  ([app] (extents app nil))
  ([app page-ids]
   (let [{:keys [visuals]} @(:frame app)
         place (row-placer app)]
     (keep (fn [[id anchor]]
             (when-let [{:keys [geometry pair-shift]} (get visuals id)]
               {:position (place anchor pair-shift) :width (:width geometry) :height (:height geometry)}))
           (cond-> (targets app) page-ids (select-keys page-ids))))))

(defn box
  "[least most] corners around where the pages belong."
  [app]
  (let [page-extents (extents app)]
    (if (empty? page-extents)
      [[0 0 0] [0 0 0]]
      (reduce (fn [[[least-x least-y least-z] [most-x most-y most-z]] {[x y z] :position :keys [width height]}]
                (let [half-width (* 0.5 width)
                      half-height (* 0.5 height)]
                  [[(min least-x (- x half-width)) (min least-y (- y half-height)) (min least-z (- z half-width))]
                   [(max most-x (+ x half-width)) (max most-y (+ y half-height)) (max most-z (+ z half-width))]]))
              [[##Inf ##Inf ##Inf] [##-Inf ##-Inf ##-Inf]]
              page-extents))))

(defn- camera-box
  "[least-across most-across least-rise most-rise nearest farthest]."
  [page-extents ^js right ^js up ^js forward]
  (let [along (fn [^js direction [x y z]]
                (+ (* x (.-x direction)) (* y (.-y direction)) (* z (.-z direction))))]
    (reduce (fn [[least-across most-across least-rise most-rise nearest farthest] {:keys [position width height]}]
              (let [across (along right position)
                    rise (along up position)
                    depth (along forward position)]
                [(min least-across (- across (* 0.5 width))) (max most-across (+ across (* 0.5 width)))
                 (min least-rise (- rise (* 0.5 height))) (max most-rise (+ rise (* 0.5 height)))
                 (min nearest depth) (max farthest depth)]))
            [##Inf ##-Inf ##Inf ##-Inf ##Inf ##-Inf]
            page-extents)))

(defn center
  "Of the box around the pages as the camera sees it."
  ([app] (center app (extents app)))
  ([app page-extents]
   (if (empty? page-extents)
     [0 0 0]
     (let [{:keys [right up forward]} (camera/basis app)
           [least-across most-across least-rise most-rise nearest farthest] (camera-box page-extents right up forward)]
       (reduce add [0 0 0] [(scale-by (* 0.5 (+ least-across most-across)) (camera/vector-of right))
                            (scale-by (* 0.5 (+ least-rise most-rise)) (camera/vector-of up))
                            (scale-by (* 0.5 (+ nearest farthest)) (camera/vector-of forward))])))))

(defn folder-extent [app directory]
  (let [{:keys [directory-visuals visuals]} @(:frame app)
        place (row-placer app)
        members (keep (fn [id]
                        (when-let [anchor (anchor-of app id)]
                          (let [{:keys [geometry pair-shift]} (get visuals id)]
                            {:position (place anchor pair-shift) :radius (scene/layout-radius geometry)})))
                      (get-in directory-visuals [directory :member-ids]))]
    (when (seq members)
      (folders/folder-extent members))))
