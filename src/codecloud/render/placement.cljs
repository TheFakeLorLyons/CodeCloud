(ns codecloud.render.placement
  "Where every page belongs, from a force simulation or a ranked wall,
  scaled by the spacing about the pivot. The frame holds :placement,
  :spacing, and :targets."
  (:require [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.layout :as layout]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.scene :as scene]
            [codecloud.render.camera :as camera]
            [codecloud.render.folders :as folders]
            [codecloud.render.navigation :as navigation]))

(def ^:private spacing-tolerance
  "How near the spacing must come to its target to count as there."
  0.0005)

(defn- add [first-vector second-vector] (mapv + first-vector second-vector))

(defn- subtract [from-vector taken-vector] (mapv - from-vector taken-vector))

(defn- scale-by [factor vector-value] (mapv #(* factor %) vector-value))

(defn- average [points]
  (if (seq points)
    (scale-by (/ 1 (count points)) (reduce add [0 0 0] points))
    [0 0 0]))

;; Layout positions

(defn layout-positions
  "Map of the id of each page the layout places to [x y z] before
  spacing, from the simulation or the wall."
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
  "World positions of wall slots on the plane through `center` spanned by
  the camera's right and up directions."
  [slots center app]
  (let [{:keys [right up]} (camera/basis app)
        right-vector (camera/vector-of right)
        up-vector (camera/vector-of up)]
    (into {}
          (map (fn [[id [x y]]] [id (add center (add (scale-by x right-vector) (scale-by y up-vector)))]))
          slots)))

(defn- shown-pages
  "The shown pages as the layout reads them: their visuals, the snapshot,
  the visuals it places, which merge paired pages, its nodes, and the
  links between them."
  [visuals snapshot visible-ids]
  (let [placed (pairing/layout-visuals visuals)]
    {:visuals visuals
     :snapshot snapshot
     :placed placed
     :nodes (scene/layout-nodes placed)
     :edges (pairing/placed-links (scene/layout-links snapshot visible-ids) visuals)}))

(defn- simulation-shape
  "What fixes a simulation of the shown pages besides their room: the
  arrangement, the pages with their folders, and the links between them."
  [arrangement-key nodes edges]
  [arrangement-key (into #{} (map #(dissoc % :radius)) nodes) (set edges)])

(defn- start-placement
  "A fresh placement for `arrangement-key` from the shown pages, starting
  where the pages stand so they travel to their new places."
  [app arrangement-key {:keys [visuals snapshot placed nodes edges]} previous-positions changed-arrangement?]
  (let [{:keys [kind slots links options folder-plan order]} (arrangement/layout-request arrangement-key snapshot placed
                                                                                          edges scene/layout-radius)]
    (if (= :slots kind)
      {:arrangement arrangement-key
       :order order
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
  "`placement` keeping its simulation and every page where it stands,
  with the room each page now claims. When a page outgrew its room, the
  folders' anchors follow the new sizes too."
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
  "Brings the placement in line with the shown pages. `rebuild` :always
  restarts it, as a new arrangement does; :new-snapshot restarts only when
  pages, folders, or links changed. Otherwise pages keep their places."
  [app {:keys [visuals previous-visuals snapshot visible-ids arrangement-key rebuild]}]
  (let [{:keys [placement]} @(:frame app)
        changed-arrangement? (not= arrangement-key (:arrangement placement))]
    (if (or rebuild changed-arrangement? (nil? placement))
      (let [shown (shown-pages visuals snapshot visible-ids)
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
                   (start-placement app arrangement-key (shown-pages visuals snapshot visible-ids)
                                    (layout-positions app) false))))))))

(defn settled?
  "True once the layout has come to rest."
  [app]
  (if-let [simulation (get-in @(:frame app) [:placement :simulation])]
    (not (layout/moving? simulation))
    true))

(defn ready?
  "True once there is a placement to draw from."
  [app]
  (some? (:placement @(:frame app))))

;; Spacing

(defn- spacing [app]
  (:spacing @(:frame app) {:scale 1.0 :offset [0 0 0]}))

(defn to-world
  "World position of a layout position under the current spacing."
  [app raw-position]
  (let [{:keys [scale offset]} (spacing app)]
    (add (scale-by scale raw-position) offset)))

(defn aim-spacing!
  "Sets the spacing the cloud eases toward, keeping the pivot in place.
  Before the first layout it applies at once."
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

(defn- ease-spacing!
  "Moves the spacing toward its target, holding the anchor still."
  [app elapsed]
  (let [{:keys [scale target anchor-world anchor-layout] :as current} (spacing app)
        rate 5.0]
    (when (and target anchor-layout (> (js/Math.abs (- target scale)) spacing-tolerance))
      (let [eased (+ scale (* (- target scale) (- 1 (js/Math.exp (- (* rate elapsed))))))
            next-scale (if (< (js/Math.abs (- target eased)) spacing-tolerance) target eased)]
        (swap! (:frame app) assoc :spacing
               (assoc current
                      :scale next-scale
                      :offset (subtract anchor-world (scale-by next-scale anchor-layout))))))))

(defn spacing-moving?
  "True while the spacing eases toward a new value."
  [app]
  (let [{:keys [scale target]} (spacing app)]
    (and target (> (js/Math.abs (- target scale)) spacing-tolerance))))

;; Each frame

(defn- refresh-targets!
  "Works out every page's world target from the layout and the spacing."
  [app]
  (let [{:keys [placement] frame-spacing :spacing} @(:frame app)]
    (swap! (:frame app) assoc
           :targets (into {} (map (fn [[id raw-position]] [id (to-world app raw-position)])) (page-positions app))
           :targets-for [placement frame-spacing])))

(defn presettle!
  "Runs a moving layout ahead toward rest within a time budget and works
  out the targets it reaches, so the cloud opens close to its final shape
  and a flight heads where its pages come to stand, a page just shown
  among them."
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
  "Steps the layout and the spacing, and works out every page's world
  target again when either moved or the placement changed."
  [app elapsed]
  (let [{:keys [placement]} @(:frame app)
        simulation (:simulation placement)
        layout-moving? (and simulation (layout/moving? simulation))]
    ;; The layout steps at the same pace however often frames come, so
    ;; a large cloud drawing fewer frames settles as soon as a small one.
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
  "Map of page id to where the layout puts it this frame, in world units.
  A page in a row of paired pages stands aside from there by its
  :pair-shift."
  [app]
  (:targets @(:frame app) {}))

(defn anchor-of
  "Where the layout puts page `id` this frame."
  [app id]
  (get (targets app) id))

(defn- row-placer
  "A function from a page's layout anchor and its page-local shift in a
  row of paired pages to where the page stands, the shift's axes
  following the camera as it faces now."
  [app]
  (let [{:keys [right up]} (camera/basis app)
        right-vector (camera/vector-of right)
        up-vector (camera/vector-of up)]
    (fn [anchor shift]
      (if-let [[local-x local-y] shift]
        (add anchor (add (scale-by local-x right-vector) (scale-by local-y up-vector)))
        anchor))))

(defn target-of
  "Where page `id` belongs this frame, in world units."
  [app id]
  (when-let [anchor (anchor-of app id)]
    ((row-placer app) anchor (get-in @(:frame app) [:visuals id :pair-shift]))))

(defn extents
  "Every shown page as {:position :width :height} where it belongs."
  [app]
  (let [{:keys [visuals]} @(:frame app)
        place (row-placer app)]
    (keep (fn [[id anchor]]
            (when-let [{:keys [geometry pair-shift]} (get visuals id)]
              {:position (place anchor pair-shift) :width (:width geometry) :height (:height geometry)}))
          (targets app))))

(defn- camera-box
  "Bounds of pages {:position :width :height} along the camera's `right`,
  `up`, and `forward`, as [least-across most-across least-rise most-rise
  nearest farthest]."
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
  "Middle of the camera-square box holding every page at home, or the
  `page-extents` given. Framing it centers the cloud however its pages
  are sized, as on a ranked wall."
  ([app] (center app (extents app)))
  ([app page-extents]
   (if (empty? page-extents)
     [0 0 0]
     (let [{:keys [right up forward]} (camera/basis app)
           [least-across most-across least-rise most-rise nearest farthest] (camera-box page-extents right up forward)]
       (reduce add [0 0 0] [(scale-by (* 0.5 (+ least-across most-across)) (camera/vector-of right))
                            (scale-by (* 0.5 (+ least-rise most-rise)) (camera/vector-of up))
                            (scale-by (* 0.5 (+ nearest farthest)) (camera/vector-of forward))])))))

(defn folder-extent
  "Center and radius of a folder's pages where they belong."
  [app directory]
  (let [{:keys [directory-visuals visuals]} @(:frame app)
        place (row-placer app)
        members (keep (fn [id]
                        (when-let [anchor (anchor-of app id)]
                          (let [{:keys [geometry pair-shift]} (get visuals id)]
                            {:position (place anchor pair-shift) :radius (scene/layout-radius geometry)})))
                      (get-in directory-visuals [directory :member-ids]))]
    (when (seq members)
      (folders/folder-extent members))))

(defn order
  "Ids in a ranked arrangement's order, or nil."
  [app]
  (get-in @(:frame app) [:placement :order]))
