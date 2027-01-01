(ns codecloud.harness.hooks
  "What the browser jobs read and call, on the window."
  (:require [cljs.reader :as reader]
            [codecloud.harness.agents :as agents]
            [codecloud.harness.common :as common]
            [codecloud.harness.editing :as editing]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.models :as models]
            [codecloud.render.backdrop :as backdrop]
            [codecloud.render.board :as board]
            [codecloud.render.camera :as camera]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.flights :as flights]
            [codecloud.render.gestures :as gestures]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]))

(defonce sent-types
  (atom []))

(defn- ready-to-point-into?
  "The page is where it comes to rest, and readable."
  [app namespace-id]
  (when-let [{:keys [position pixels-per-unit] :as page-object} (pages/page-of (:page-layer app) namespace-id)]
    (let [closest-pixels 1
          distance-left (apply js/Math.hypot (map - position (flights/settled-center app namespace-id)))]
      (and (gestures/readable-code? {:kind :code :page page-object})
           (< (* distance-left pixels-per-unit) closest-pixels)))))

(defn- highlighting-counts
  "An atom, {source-key times}, counting from now."
  [page-layer]
  (let [counts (atom {})]
    (add-watch (:highlighted page-layer) ::counts
               (fn [_watch-key _cache {entries-before :entries} {entries-after :entries}]
                 (doseq [source-key (keys entries-after)
                         :when (not (contains? entries-before source-key))]
                   (swap! counts update source-key (fnil inc 0)))))
    counts))

(defn expose!
  "What the browser jobs read and call."
  [started transport]
  (let [highlighted (highlighting-counts (:page-layer started))
        visitor-delay 1500]
    (set! (.-codecloudApp js/window) started)
    (set! (.-codecloudDispatch js/window) (fn [event-text] ((:dispatch! started) (reader/read-string event-text))))
    (set! (.-codecloudDeliver js/window) (fn [message-text]
                                           (let [message (reader/read-string message-text)]
                                             ;; A script's presence becomes the harness's
                                             ;; own.
                                             (when (= :host/presence (:type message))
                                               (reset! agents/acted-presence (select-keys message [:agents :pins])))
                                             ((:deliver! transport) message))))
    (set! (.-codecloudScreenOf js/window)
          (fn [namespace-id]
            (when-let [{:keys [screen-x screen-y half-width-pixels half-height-pixels]}
                       (pages/page-of (:page-layer started) namespace-id)]
              #js [screen-x screen-y half-width-pixels half-height-pixels])))
    (set! (.-codecloudPointOf js/window)
          (fn [namespace-id path line visual-column]
            (when-let [page-object (pages/page-of (:page-layer started) namespace-id)]
              (some-> (editing-view/line-screen-point page-object path line visual-column) clj->js))))
    (set! (.-codecloudPointOnSlide js/window)
          (fn [path line visual-column proposed?]
            (let [{layer :page-layer} (board/on-board started)]
              (some->> (pages/pages-with layer path)
                       (keep #(pages/page-with-lines layer (:id %) proposed?))
                       (some #(editing-view/line-screen-point % path line visual-column))
                       clj->js))))
    (set! (.-codecloudReadyToPointInto js/window) (fn [namespace-id] (ready-to-point-into? started namespace-id)))
    (set! (.-codecloudFlying js/window) (fn [] (navigation/flying? (:controller started))))
    (set! (.-codecloudView js/window)
          ;; [x y z distance azimuth] of the cloud's camera, or the slide's.
          (fn [on-slide?]
            (let [{:keys [controller]} (if on-slide? @(:own (:cloud-on-slide started)) started)]
              (clj->js (conj (navigation/target-position controller) (navigation/distance controller) (.-theta ^js (:spherical controller)))))))
    (set! (.-codecloudStateAt js/window)
          (fn [path-text] (pr-str (get-in @(:state started) (reader/read-string path-text)))))
    (set! (.-codecloudFindBoxes js/window)
          (fn []
            ;; [shown current], the current ones drawn stronger.
            (let [shown (filter #(.-visible ^js %) @(:fills (:find-layer started)))
                  current-strength 0.3]
              #js [(count shown) (count (filter #(> (.. ^js % -material -opacity) current-strength) shown))])))
    (set! (.-codecloudMarkedLines js/window)
          ;; How many lines of a page are drawn with a box or a seam.
          (fn [namespace-id]
            (count (filter #(some % line-marks/mark-keys) (get-in (pages/page-of (:page-layer started) namespace-id) [:drawn-rows :rows])))))
    (set! (.-codecloudSettled js/window)
          ;; Pages also glide on their own, as one that search brings closer.
          (fn [] (and (placement/settled? started) (not (pages/changed? (:page-layer started))))))
    (set! (.-codecloudSent js/window) (fn [] (pr-str @sent-types)))
    (set! (.-codecloudAsked js/window) (fn [] (pr-str @editing/asked-intents)))
    (set! (.-codecloudDrawing js/window)
          (fn []
            ;; [draw-calls triangles objects changed?] of the last frame.
            (let [^js render-info (.. ^js (:renderer started) -info -render)
                  objects (volatile! 0)]
              (.traverse ^js (:scene started) (fn [_object] (vswap! objects inc)))
              #js [(.-calls render-info) (.-triangles render-info) @objects (pages/changed? (:page-layer started))])))
    (set! (.-codecloudHighlighted js/window)
          (fn [] #js [(count @highlighted) (reduce + (vals @highlighted))]))
    (set! (.-codecloudMinimaps js/window)
          (fn [] (into-array (keep #(when (:first-row (:minimap %)) (:id %)) (pages/all-pages (:page-layer started))))))
    (set! (.-codecloudLit js/window)
          (fn [] (pr-str (mapv (juxt :text :style) (:lights (:inspection @(:frame started)))))))
    (set! (.-codecloudPartPoint js/window)
          ;; [x y] where a model's part is under the pointer, or nil.
          (fn [part-name]
            (let [{:keys [width height]} (camera/viewport started)
                  {:keys [state]} (:models started)
                  part-at (fn [[x y]] (get-in (gestures/pick started (dec (/ (* 2 x) width)) (- 1 (/ (* 2 y) height))) [:part :name]))
                  within (fn [least most share] (+ least (* share (- most least))))]
              (->> (for [{:keys [parts seat hidden?]} (vals (:models @state))
                         :when (and seat (not hidden?))
                         {:keys [box]} (filter #(= part-name (:name %)) parts)
                         :let [[least most] (models/placed-box seat box)]
                         share-x [0.5 0.3 0.7]
                         share-z [0.5 0.8]]
                     (camera/screen-point started (mapv within least most [share-x 0.6 share-z])))
                   (some #(when (= part-name (part-at %)) (into-array (take 2 %))))))))
    (set! (.-codecloudModels js/window)
          ;; What models are lit and how many lines they mark.
          (fn []
            (let [{:keys [state marks]} (:models started)]
              (pr-str {:parts (into {} (for [{:keys [parts]} (vals (:models @state))
                                             {part-name :name :keys [^js lit]} parts]
                                         [part-name (pos? (.-value lit))]))
                       :marked-lines (count (filter #(.-visible ^js %) @marks))}))))
    (set! (.-codecloudTurn js/window)
          (fn [azimuth polar]
            (let [^js spherical (:spherical (:controller started))]
              (set! (.-theta spherical) azimuth)
              (set! (.-phi spherical) polar))))
    (when-let [visitor (common/query-parameter "visitor")]
      (js/setTimeout #(backdrop/send-for! (:backdrop started) (keyword visitor)) visitor-delay))))
