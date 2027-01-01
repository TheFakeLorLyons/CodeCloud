(ns codecloud.render.presence-view
  "Where agents work: badges at their lines, fading bands over lines read,
  glowing changes, and pins."
  (:require [clojure.string :as string]
            [codecloud.agents.roster :as roster]
            [codecloud.collections :as collections]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.icons :as icons]
            [codecloud.render.pages :as pages]
            [codecloud.render.planes :as planes]))

(defn create-layer
  "Clicks go to `dispatch`."
  [^js labels-root dispatch]
  (let [root (dom/element [:div.presence-layer])]
    (.after labels-root root)
    {:root root
     :dispatch dispatch
     :chips (atom [])
     :meshes (atom [])
     :shown (atom {:badges {} :pins {} :index nil})}))

;; What the layer knows of pages

(defn- paths-to-pages
  "Worked out once for each snapshot."
  [{:keys [shown]} snapshot]
  (let [[indexed-snapshot by-path] (:index @shown)]
    (if (identical? indexed-snapshot snapshot)
      by-path
      (let [built (presence-state/page-index snapshot)]
        (swap! shown assoc :index [snapshot built])
        built))))

(defn- showing? [page-object]
  (and page-object (:on-screen? page-object) (not (:leaving? page-object)) (> (:opacity page-object 0) 0.05)))

(def ^:private cell-room
  "[left right] pixels a mark needs inside a grid cell."
  {:badge [14 14] :pin [2 32] :chip [80 4]})

(defn- file-line-count [page-object path]
  (some #(when (= path (:path %)) (:line-count %)) (:files (:visual page-object))))

(defn- line-point
  "On the page's left edge, or its right with `right?`. nil when the page
  doesn't hold the file."
  [page-object path line right?]
  (when-let [line-count (file-line-count page-object path)]
    (when-let [[_ y] (editing-view/line-screen-point page-object path (dec (min (max 1 (or line 1)) (max 1 line-count))) 0)]
      (let [[left-room right-room] (cell-room (if right? :pin :badge))
            point (pages/within-cell page-object
                                     [(if right?
                                        (+ (:screen-x page-object) (:half-width-pixels page-object))
                                        (- (:screen-x page-object) (:half-width-pixels page-object)))
                                      y]
                                     left-room
                                     right-room)]
        (when-not (pages/hidden-at? page-object point)
          point)))))

(def ^:private color-hex
  (memoize (fn [hue theme-key] (color/oklch->hex (presence-state/agent-color hue theme-key)))))

(def ^:private color-rgb
  (memoize (fn [hue theme-key] (color/oklch->rgb (presence-state/agent-color hue theme-key)))))

;; Bands, glows, and gutter marks

(defn- covered-spans
  "The whole file when the lines aren't known."
  [page-object path start end]
  (when-let [line-count (when-not (get-in page-object [:visual :committed?]) (file-line-count page-object path))]
    (let [{:keys [geometry files]} (:visual page-object)
          last-line (max 1 line-count)
          first-shown (min (max 1 (or start 1)) last-line)
          last-shown (min (max first-shown (or end (if start first-shown last-line))) last-line)]
      (page/line-spans geometry files path first-shown last-shown))))

(defn- marks
  "[{:page-object :x :y :width :height :z :rgb :opacity}]."
  [{:keys [agents]} page-of-path page-layer now theme-key]
  (let [;; Strengths at their freshest: a read's band stays faint, while a
        ;; change glows and marks its gutter strongly at first.
        band-strength 0.2
        glow-strength 0.3
        gutter-strength 0.9
        gutter-width 0.3
        removal-height 0.16
        ;; Pulses for a few seconds, to catch the eye.
        pulse-milliseconds 8000
        pulse-period 1200
        page-for (fn [file-path]
                   (let [page-object (pages/page-of page-layer (get page-of-path file-path))]
                     (when (showing? page-object) page-object)))]
    (concat
     (for [{:keys [hue reads]} agents
           {:keys [path start end at]} reads
           :let [page-object (page-for path)
                 strength (presence-state/fade at now presence-state/read-lifetime)]
           :when (and page-object (pos? strength))
           span (covered-spans page-object path start end)]
       (assoc span :page-object page-object :z 0.006 :rgb (color-rgb hue theme-key)
                   :opacity (* band-strength strength (:opacity page-object))))
     (for [{:keys [hue changes]} agents
           {:keys [path start end added at]} changes
           :let [page-object (page-for path)
                 strength (presence-state/fade at now presence-state/change-lifetime)
                 age (- now at)
                 pulse (if (< age pulse-milliseconds)
                         (* (- 1 (/ age pulse-milliseconds))
                            (+ 0.5 (* 0.5 (js/Math.sin (/ (* 2 js/Math.PI age) pulse-period)))))
                         0)
                 rgb (color-rgb hue theme-key)
                 removal? (and start (= 0 added))]
           :when (and page-object (pos? strength))
           {:keys [x y width height] :as span} (covered-spans page-object path start end)
           mark [(if removal?
                   {:x x :y (+ y (* 0.5 height)) :width width :height removal-height :z 0.008
                    :opacity (* gutter-strength strength)}
                   (assoc span :z 0.007 :opacity (* glow-strength strength (+ 1 (* 0.6 pulse)))))
                 {:x (- x (* 0.5 width) (* 0.5 gutter-width)) :y y :width gutter-width :height height :z 0.008
                  :opacity (* gutter-strength strength)}]]
       (assoc mark :page-object page-object :rgb rgb
                   :opacity (* (:opacity mark) (:opacity page-object)))))))

(defn- draw-marks! [layer drawn]
  (let [most-marks 600
        shown (take most-marks drawn)]
    (doseq [[index {:keys [page-object x y z width height opacity] [red green blue] :rgb}] (map-indexed vector shown)]
      (let [^js mesh (planes/pooled-mesh! (:meshes layer) index)]
        (planes/adopt! (:group page-object) mesh)
        (.set (.-position mesh) x y z)
        (.set (.-scale mesh) (max 0.001 width) (max 0.001 height) 1)
        (planes/set-color! mesh [red green blue] opacity)))
    (doseq [^js mesh (drop (count shown) @(:meshes layer))]
      (set! (.-visible mesh) false))))

;; Badges

(defn- set-title! [^js element title]
  (when (not= title (.getAttribute element "title"))
    (.setAttribute element "title" title)
    (.setAttribute element "aria-label" title)))

(defn- show-on-page! [^js element [x y] page-object]
  (let [style (.-style element)]
    (set! (.-transform style) (dom/translation x y))
    (set! (.-opacity style) (str (:opacity page-object 1)))
    (set! (.-display style) "")))

(defn- badge-element [{:keys [dispatch]} agent-id]
  (dom/element [:button.agent-badge {:type "button"
                                     :data-agent agent-id
                                     :on-click (fn [^js event]
                                                 (.stopPropagation event)
                                                 (dispatch [:open-pane :coworkers]))}
                [:span.agent-doing]
                [:span.agent-initials]]))

(defn- badge-at! [{:keys [^js root shown] :as layer} agent-id]
  (or (get-in @shown [:badges agent-id :element])
      (let [^js element (badge-element layer agent-id)]
        (.appendChild root element)
        (swap! shown assoc-in [:badges agent-id :element] element)
        element)))

(defn- badge-title [{agent-name :name :keys [doing intent present? place]}]
  (str agent-name
       (when (false? present?) ", no longer connected")
       (when doing (str ": " doing))
       (when (and intent (not= intent doing)) (str ". Intends " intent))
       (when place (str ". At " (:path place) ", line " (:line place)))
       "."))

(defn- eased [progress]
  (let [clipped (collections/clamp 0 1 progress)]
    (- 1 (* (- 1 clipped) (- 1 clipped) (- 1 clipped)))))

(defn- badge-point
  "Flies for a moment when the agent moves. Both ends follow their pages."
  [{:keys [shown]} agent-id target page-of-path page-layer now]
  (let [flight-milliseconds 700
        known (get-in @shown [:badges agent-id])
        {:keys [previous moved-at]} (if (= target (:shown-target known))
                                      known
                                      (let [moved {:shown-target target :previous (:shown-target known) :moved-at now}]
                                        (swap! shown update-in [:badges agent-id] merge moved)
                                        moved))
        point-of (fn [{:keys [path line]}]
                   (let [page-object (pages/page-of page-layer (get page-of-path path))]
                     (when (showing? page-object) (line-point page-object path line false))))
        to-point (point-of target)
        from-point (when previous (point-of previous))
        progress (eased (/ (- now (or moved-at now)) flight-milliseconds))]
    (cond
      (nil? to-point) nil
      (or (nil? from-point) (>= progress 1)) to-point
      :else [(+ (first from-point) (* progress (- (first to-point) (first from-point))))
             (+ (second from-point) (* progress (- (second to-point) (second from-point))))])))

(defn- draw-badges!
  "Agents at one place stack."
  [{:keys [shown] :as layer} {:keys [agents following]} page-of-path page-layer now theme-key]
  (let [stack-pixels 26
        readable-pixels 4
        placed (for [{:keys [id place] :as agent} agents
                     :let [page-object (pages/page-of page-layer (get page-of-path (:path place)))
                           point (when (and place (showing? page-object))
                                   (badge-point layer id place page-of-path page-layer now))]
                     :when point]
                 [agent point page-object])
        stacked (map (fn [[agent point page-object]]
                       (let [below (count (filter (fn [[other other-point]]
                                                    (and (neg? (compare (:id other) (:id agent)))
                                                         (< (js/Math.abs (- (second other-point) (second point))) stack-pixels)
                                                         (< (js/Math.abs (- (first other-point) (first point))) stack-pixels)))
                                                  placed))]
                         [agent [(first point) (+ (second point) (* below stack-pixels))] page-object]))
                     placed)
        placed-ids (into #{} (map (comp :id first)) placed)]
    (doseq [[{:keys [id hue initials doing present?] :as agent} point page-object] stacked]
      (let [^js element (badge-at! layer id)]
        (dom/set-text! (dom/find-in element ".agent-initials") initials)
        (dom/set-text! (dom/find-in element ".agent-doing") (or doing ""))
        (set-title! element (badge-title agent))
        (.setProperty (.-style element) "--agent" (color-hex hue theme-key))
        (dom/toggle-class! element "is-compact" (or (some? (:clip page-object))
                                                     (< (:pixels-per-unit page-object 0) readable-pixels)))
        (dom/toggle-class! element "is-gone" (false? present?))
        (dom/toggle-class! element "is-followed" (= following id))
        (show-on-page! element point page-object)))
    (doseq [[agent-id {:keys [^js element]}] (:badges @shown)
            :when (and element (not (contains? placed-ids agent-id)))]
      (set! (.. element -style -display) "none"))
    (let [present-ids (into #{} (map :id) agents)]
      (doseq [[agent-id {:keys [^js element]}] (:badges @shown)
              :when (not (contains? present-ids agent-id))]
        (some-> element .remove)
        (swap! shown update :badges dissoc agent-id)))))

;; Chips counting the lines changed on a page

(defn- chip-text [{:keys [added removed whole?]}]
  (if (and whole? (zero? added) (zero? removed))
    "changed"
    (str "+" added " −" removed)))

(defn- chip-title [{:keys [agents whole?]}]
  (str "Changed lately by " (if (= 1 (count agents)) (first agents) (str (count agents) " agents: " (string/join ", " agents)))
       (when whole? ", lines unknown for some changes")
       ". CodeCloud credits a change to the agent that last read its file, so the name is a guess."))

(defn- chip-point
  "The page's top right corner, kept inside its grid cell."
  [{:keys [clip] :as page-object}]
  (let [[left-room right-room] (:chip cell-room)
        chip-rise 24
        [x y] (pages/within-cell page-object
                                 [(+ (:screen-x page-object) (:half-width-pixels page-object))
                                  (- (:screen-y page-object) (:half-height-pixels page-object))]
                                 left-room
                                 right-room)]
    [x (if clip (max y (+ (:top clip) chip-rise)) y)]))

(defn- draw-chips! [layer presence-state page-of-path page-layer now]
  (let [shown (for [[page-id total] (presence-state/page-changes presence-state page-of-path now)
                    :let [page-object (pages/page-of page-layer page-id)
                          point (when (showing? page-object) (chip-point page-object))]
                    :when (and point (not (pages/hidden-at? page-object point)))]
                [total page-object point])]
    (doseq [[index [total page-object point]] (map-indexed vector shown)]
      (let [^js chip (dom/pooled-element! (:root layer) (:chips layer) index [:span.change-chip])]
        (dom/set-text! chip (chip-text total))
        (set-title! chip (chip-title total))
        (show-on-page! chip point page-object)))
    (doseq [^js chip (drop (count shown) @(:chips layer))]
      (set! (.. chip -style -display) "none"))))

;; Pins

(defn- pin-element [{:keys [dispatch]} pin-id]
  (dom/element [:button.agent-pin {:type "button"
                                   :data-pin pin-id
                                   :on-click (fn [^js event]
                                               (.stopPropagation event)
                                               (dispatch [:show-pin pin-id]))}
                icons/pin
                [:span.agent-pin-note]]))

(defn- draw-pins!
  "The note shows once the page is readable."
  [{:keys [^js root shown] :as layer} {:keys [agents pins]} page-of-path page-layer theme-key]
  (let [readable-pixels 6
        by-id (into {} (map (juxt :id identity)) agents)
        live-ids (into #{} (map :id) pins)]
    (doseq [{:keys [id agent-id path line note]} pins]
      (let [^js element (or (get-in @shown [:pins id])
                            (let [made (pin-element layer id)]
                              (.appendChild root made)
                              (swap! shown assoc-in [:pins id] made)
                              made))
            page-object (pages/page-of page-layer (get page-of-path path))
            point (when (showing? page-object) (line-point page-object path line true))
            {agent-name :name :keys [hue]} (get by-id agent-id)
            title (str (roster/agent-words agent-name) " pointed here: " note " Click to fly to line " line ".")]
        (if-not point
          (set! (.. element -style -display) "none")
          (do
            (dom/set-text! (dom/find-in element ".agent-pin-note") note)
            (set-title! element title)
            (.setProperty (.-style element) "--agent" (color-hex (or hue 220) theme-key))
            (dom/toggle-class! element "is-compact" (or (some? (:clip page-object))
                                                         (< (:pixels-per-unit page-object 0) readable-pixels)))
            (show-on-page! element point page-object)))))
    (doseq [[pin-id ^js element] (:pins @shown)
            :when (not (contains? live-ids pin-id))]
      (.remove element)
      (swap! shown update :pins dissoc pin-id))))

(defn update!
  "Nothing while a commit shows."
  [layer page-layer {:keys [snapshot] presence-state :presence} theme-key]
  (let [now (js/Date.now)
        working? (= :working-tree (:id snapshot))
        shown (if working? presence-state {:agents [] :pins []})
        page-of-path (if working? (paths-to-pages layer snapshot) {})]
    (draw-marks! layer (marks shown page-of-path page-layer now theme-key))
    (draw-badges! layer shown page-of-path page-layer now theme-key)
    (draw-chips! layer shown page-of-path page-layer now)
    (draw-pins! layer shown page-of-path page-layer theme-key)))
