(ns codecloud.render.overlay
  "What the overlay needs each frame: labels, folder clouds on screen, and
  the hovered thing."
  (:require [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.wording :as wording]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.camera :as camera]
            [codecloud.render.gestures :as gestures]
            [codecloud.render.grid :as grid]
            [codecloud.render.inspect-view :as inspect-view]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.windows :as windows]))

(defn folder-screens
  "From {path {:center :radius}}."
  [app extents]
  (let [^js camera (:camera app)
        {:keys [forward]} (camera/basis app)
        {:keys [width height]} (camera/viewport app)]
    (into {}
          (map (fn [[path {:keys [center radius]}]]
                 (let [depth (camera/depth-along camera forward center)
                       [screen-x screen-y] (camera/screen-point app center)
                       radius-pixels (if (pos? depth)
                                       (* radius (zoom/pixels-per-unit depth navigation/field-of-view height))
                                       0)]
                   [path {:center center
                          :depth depth
                          :screen-x screen-x
                          :screen-y screen-y
                          :radius-pixels radius-pixels
                          :on-screen? (and (pos? depth)
                                           (< (- screen-x radius-pixels) width) (> (+ screen-x radius-pixels) 0)
                                           (< (- screen-y radius-pixels) height) (> (+ screen-y radius-pixels) 0))}])))
          extents)))

(defn- lifted-rectangle [app]
  (when-let [page-object (some->> (get-in @(:frame app) [:lifts :page :id]) (pages/page-of (:page-layer app)))]
    (let [{:keys [screen-x screen-y half-width-pixels half-height-pixels]} page-object
          title-room 24]
      {:left (- screen-x half-width-pixels) :right (+ screen-x half-width-pixels)
       :top (- screen-y half-height-pixels title-room) :bottom (+ screen-y half-height-pixels)})))

(def ^:private numbers-per-occluder 5)

(defn- occluder-table
  "{:ids :extents} of pages solid enough to hide a label, nearest first.
  Each has its depth, left, right, top, and bottom."
  [app]
  (let [least-solid 0.45
        solid #js []]
    (doseq [{:keys [on-screen? opacity depth] :as page-object} (pages/all-pages (:page-layer app))]
      (when (and on-screen? (> (or opacity 0) least-solid))
        (.push solid #js {:page page-object :depth depth})))
    (.sort solid (fn [^js first-page ^js second-page] (- (.-depth first-page) (.-depth second-page))))
    (let [extents (js/Float64Array. (* numbers-per-occluder (.-length solid)))]
      (dotimes [index (.-length solid)]
        (let [{:keys [depth screen-x screen-y half-width-pixels half-height-pixels]} (.-page ^js (aget solid index))]
          (.set extents
                #js [depth
                     (- screen-x half-width-pixels) (+ screen-x half-width-pixels)
                     (- screen-y half-height-pixels) (+ screen-y half-height-pixels)]
                (* numbers-per-occluder index))))
      {:ids (.map solid (fn [^js occluder] (:id (.-page occluder))))
       :extents extents})))

(defn- covered? [{:keys [^js ids ^js/Float64Array extents]} own-id x y depth]
  (let [nearer-depth (* 0.98 depth)
        occluder-count (.-length ids)]
    (loop [index 0]
      (let [start (* numbers-per-occluder index)]
        (cond
          (or (>= index occluder-count) (>= (aget extents start) nearer-depth)) false
          (and (< (aget extents (+ start 1)) x (aget extents (+ start 2)))
               (< (aget extents (+ start 3)) y (aget extents (+ start 4)))
               (not= own-id (aget ids index))) true
          :else (recur (inc index)))))))

(defn- clear-test [app]
  (let [occluders (occluder-table app)
        clear-of (lifted-rectangle app)]
    (fn [{{[kind id] :key} :label :keys [x y depth]}]
      (not (or (covered? occluders (when (= :page kind) id) x y depth)
               (and clear-of
                    (< (:left clear-of) x (:right clear-of))
                    (< (:top clear-of) y (:bottom clear-of))))))))

(def ^:private page-label
  (let [label-of-visual (js/WeakMap.)]
    (fn [id {:keys [rank prefix leaf] :as visual}]
      (or (.get label-of-visual visual)
          (let [label {:key [:page id]
                       :kind :page
                       :badge (when rank (str "#" rank))
                       :prefix prefix
                       :leaf leaf
                       :classes {"is-cyclic" (:cyclic? visual)
                                 "is-looped" (:cycle-warning? visual)
                                 "is-parse-error" (:parse-error? visual)
                                 "is-dim" (< (:emphasis visual 1) 0.5)}}]
            (.set label-of-visual visual label)
            label)))))

(defn- page-labels
  "For pages too far away to read their name band."
  [app state lifting?]
  (let [readable-pixels 9
        label-gap 3]
    (for [page-object (pages/all-pages (:page-layer app))
          :let [{:keys [id visual on-screen? pixels-per-unit screen-x screen-y half-height-pixels opacity]} page-object]
          :when (and on-screen? (< pixels-per-unit readable-pixels) (> (or opacity 0) 0.12)
                     (not (:leaving? page-object))
                     (not (and lifting? (< (:emphasis visual 1) 0.5))))]
      {:label (page-label id visual)
       :x screen-x
       :y (- screen-y (max 0 half-height-pixels) label-gap)
       :depth (:depth page-object)
       ;; Hovered and lifted pages first, then pages in a cycle, the top of a
       ;; ranked wall, and large, important pages.
       :priority (+ (:importance visual 0)
                    (* 0.004 half-height-pixels)
                    (if (or (= id (:hovered-id state)) (:lifted? visual)) 10 0)
                    (if (:cyclic? visual) 0.5 0)
                    (if-let [rank (:rank visual)] (/ 4 rank) 0))})))

(defn- folder-labels [app lifting?]
  (let [{:keys [directory-visuals hover] screens :folder-screens} @(:frame app)
        smallest-pixels 26
        largest-share 0.9
        label-rise 0.72]
    (for [[path {:keys [screen-x screen-y radius-pixels on-screen? depth]}] screens
          :let [{:keys [prefix leaf emphasis]} (get directory-visuals path)]
          :when (and on-screen? (< smallest-pixels radius-pixels (* largest-share (camera/viewport-height app)))
                     (not (and lifting? (< (or emphasis 1) 0.5))))]
      {:label {:key [:folder path]
               :kind :folder
               :prefix prefix
               :leaf leaf
               :classes {"is-dim" (< (or emphasis 1) 0.5)}}
       :x screen-x
       :y (- screen-y (* label-rise radius-pixels))
       :depth depth
       :priority (+ 1.4 (* 0.002 radius-pixels) (if (= path (:path hover)) 10 0))})))

(defn label-candidates
  "With the test that keeps them clear of nearer pages."
  [app]
  (let [state @(:state app)
        lifting? (seq (:lifts @(:frame app)))]
    {:candidates (remove (fn [{:keys [x y]}] (grid/covers? app x y))
                         (concat (when (arrangement/shows-folder-clouds? (:arrangement state))
                                   (folder-labels app lifting?))
                                 (when-not (= :names (:display-mode state))
                                   (page-labels app state lifting?))
                                 (windows/label-candidates (:windows app) app)))
     :clear? (clear-test app)}))

(defn refresh-hover!
  "Picks again only when the pointer moved."
  [app]
  (let [{:keys [pointer drag carried]} @(:frame app)]
    (when (and (:moved? pointer) (nil? drag) (nil? carried))
      (swap! (:frame app) assoc-in [:pointer :moved?] false)
      (let [hit (when (:inside? pointer) (gestures/pick app (:ndc-x pointer) (:ndc-y pointer)))
            hover (when hit (select-keys hit [:kind :id :node :origin :path]))
            previous (:hover @(:frame app))]
        (inspect-view/refresh! app hit (gestures/readable-code? hit))
        (swap! (:frame app) #(cond-> (assoc % :hover hover)
                               (:origin hover) (assoc :last-pointed-line (assoc (:origin hover) :namespace-id (:id hover)))))
        (when (not= (select-keys previous [:kind :id :path]) (select-keys hover [:kind :id :path]))
          (swap! (:frame app) assoc :hover-since (js/performance.now)))
        (let [hovered-id (when (contains? #{:namespace :code} (:kind hit)) (:id hit))
              committed-id (committed-view/wanted-page @(:state app) hovered-id (:committed-key? @(:frame app)))]
          (when (not= hovered-id (:hovered-id @(:state app)))
            ((:dispatch! app) [:hover hovered-id]))
          (when (not= committed-id (get-in @(:state app) [:committed-view :namespace-id]))
            ((:dispatch! app) [:show-committed committed-id])))
        (set! (.. ^js (.-domElement ^js (:renderer app)) -style -cursor)
              (cond
                (gestures/text-cursor? app hit) "text"
                hit "pointer"
                :else "grab")))))
  (when (:carried @(:frame app))
    (set! (.. ^js (.-domElement ^js (:renderer app)) -style -cursor) "grabbing")))

(defn- line-problems [state {:keys [origin]}]
  (let [line (dec (:line origin 0))
        rank {:error 0 :warning 1 :information 2 :hint 3}]
    (sort-by (comp rank :severity)
             (filter #(<= (:line %) line (:end-line %)) (get-in state [:diagnostics (:path origin)])))))

(defn shown-hover
  "Code waits for the pointer to rest, less long on a line with problems."
  [app now]
  (let [{:keys [hover hover-since pointer directory-visuals visuals carried]} @(:frame app)
        state @(:state app)
        code-hint-delay 900
        problem-delay 350
        problems (when (= :code (:kind hover)) (seq (line-problems state hover)))]
    (when (and (:inside? pointer)
               (nil? carried)
               (or problems
                   (not (and (contains? #{:namespace :code} (:kind hover))
                             (= (:id hover) (:focused-id state)))))
               (or (not= :code (:kind hover))
                   (> (- now (or hover-since now)) (if problems problem-delay code-hint-delay))))
      (case (:kind hover)
        :folder (let [folder (get directory-visuals (:path hover))]
                  (assoc hover
                         :folder folder
                         :unit-words (wording/unit-words {:namespaces (select-keys (get-in state [:snapshot :namespaces])
                                                                                   (:member-ids folder))})))
        :code (assoc hover
                     :editable? (edit-session/editable? state (:node hover) (get-in hover [:origin :path]))
                     :history? (shown/history? state)
                     :problems problems)
        :namespace (assoc hover
                          :rank (get-in visuals [(:id hover) :rank])
                          :ranked-by (:label (arrangement/arrangement (:arrangement state)))
                          :moved? (contains? (:moved-pages state) (:id hover)))
        nil))))
