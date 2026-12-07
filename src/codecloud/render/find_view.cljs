(ns codecloud.render.find-view
  "Boxes the find's matches on the edited page, the current one stronger.
  Only lines on screen are boxed, and boxes move only when the matches or
  the page's place on screen change."
  (:require ["three" :as three]
            [codecloud.presentation.color :as color]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.find-state :as find-state]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.palette :as palette]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.planes :as planes]))

(defonce ^:private outline-geometry
  (let [^js geometry (three/BufferGeometry.)]
    (.setAttribute geometry "position" (three/Float32BufferAttribute. #js [-0.5 -0.5 0 0.5 -0.5 0 0.5 0.5 0 -0.5 0.5 0] 3))
    geometry))

(defn- outline-mesh
  "A rectangle's outline, a line a pixel wide at any size, drawn over the
  page's text and unseen until given an opacity."
  []
  (let [^js outline (three/LineLoop. outline-geometry (three/LineBasicMaterial. #js {:transparent true :depthTest false
                                                                                      :depthWrite false :opacity 0}))]
    ;; Over the fills and the selection, which draw at 2.
    (set! (.-renderOrder outline) 3)
    outline))

(defn create-layer
  "Fills and outlines for the boxes, kept in pools, with the matches last
  found and what the boxes last showed."
  []
  {:fills (atom [])
   :outlines (atom [])
   :found (atom nil)
   :drawn (atom nil)})

(defn- hide-from! [{:keys [fills outlines]} first-hidden]
  (doseq [^js mesh (concat (drop first-hidden @fills) (drop first-hidden @outlines))]
    (set! (.-visible mesh) false)))

(defn- box!
  "Places one box over the piece of a match at `left`, `y`, `columns`
  wide, on one row of its line, stronger when `current?`."
  [layer slot {:keys [^js group visual opacity]} [[left y] columns] current? theme-name]
  (let [{:keys [character-width]} (:geometry visual)
        ;; A match of no characters shows as a thin bar.
        width (max (* 0.25 character-width) (* character-width columns))
        rgb (color/oklch->rgb (palette/color-of theme-name (if current? :find-current :find-match)))
        fill-strength (if current? 0.48 0.15)
        outline-strength (if current? 1 0.8)
        ^js fill (planes/pooled-mesh! (:fills layer) slot)
        ^js outline (planes/pooled-mesh! (:outlines layer) slot outline-mesh)]
    (doseq [^js mesh [fill outline]]
      (planes/adopt! group mesh)
      (.set (.-scale mesh) width 0.96 1))
    (.set (.-position fill) (+ left (* 0.5 width)) y 0.015)
    (.set (.-position outline) (+ left (* 0.5 width)) y 0.03)
    (planes/set-color! fill rgb (* fill-strength opacity))
    (planes/set-color! outline rgb (* outline-strength opacity))))

(defn update!
  "Boxes the find's matches on the page being edited while the find is
  open and the page's text reads, or hides every box."
  [layer {:keys [page-object buffer theme-name viewport] find-session :find}]
  (if-not (and (:open? find-session) page-object buffer (> (:text-share page-object) 0.4))
    (do (hide-from! layer 0)
        (reset! (:drawn layer) nil))
    (let [{:keys [visual pixels-per-unit opacity screen-y]} page-object
          matches (find-state/remembered-matches (:found layer) buffer find-session)
          current (find-state/current-index matches buffer)
          draw-key [matches current screen-y pixels-per-unit opacity (:height viewport) theme-name visual]]
      (when (not= draw-key @(:drawn layer))
        (reset! (:drawn layer) draw-key)
        (let [most-boxes 400
              path (:path buffer)
              shows-line? (memoize (fn [line]
                                     (let [[_ local-y] (editing-view/local-line-point visual path line 0)
                                           screen (- screen-y (* pixels-per-unit local-y))]
                                       (< (- pixels-per-unit) screen (+ (:height viewport) pixels-per-unit)))))
              ;; A match the line wraps through takes a box on each row.
              pieces (->> (map-indexed vector matches)
                          (filter (fn [[_index {[line] :from}]] (shows-line? line)))
                          (mapcat (fn [[index {[line from-column] :from [_ to-column] :to}]]
                                    (let [text (get (:lines buffer) line "")]
                                      (map #(vector index %)
                                           (editing-view/local-line-spans
                                            visual path line
                                            (editing-state/visual-column text from-column page/tab-size)
                                            (editing-state/visual-column text to-column page/tab-size))))))
                          (take most-boxes))]
          (doseq [[slot [index piece]] (map-indexed vector pieces)]
            (box! layer slot page-object piece (= index current) theme-name))
          (hide-from! layer (count pieces)))))))
