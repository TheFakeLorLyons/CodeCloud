(ns codecloud.render.board-gestures
  "Pointer and keyboard on a tour: typing in a slide's code, opening what it
  leaves out, looking up names, and walking from slide to slide."
  (:require [codecloud.presentation.choices :as choices]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.slide :as slide]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.render.board :as board]
            [codecloud.render.dom :as dom]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.gestures :as gestures]
            [codecloud.render.hud :as hud]
            [codecloud.render.inspect-view :as inspect-view]
            [codecloud.render.overlay :as overlay]
            [codecloud.render.pages :as pages]
            [codecloud.render.typing :as typing]))

(defn- dispatch! [app event]
  ((:dispatch! app) event))

;; What is under the pointer

(defn- hit-on
  "What `gestures/pick` tells of code, with its :lines, and :proposed? on
  one that the slide's change would add. Else :kind is :seam, where lines
  are left out above :line, or :name, the band with the file's name. nil on
  an old line that is no longer in the file. :line is one the file has."
  [app {:keys [id visual] :as page-object}]
  (let [{:keys [geometry files proposed]} visual
        {:keys [width height]} geometry
        [local-x local-y :as local] (pages/local-at-pixels page-object (:pointer @(:frame app)))
        {:keys [path namespace-id language] :as piece} (board/piece-of app id)]
    (when (and (seq path) (<= (abs local-x) (* 0.5 width)) (<= (abs local-y) (* 0.5 height)))
      (let [panel-line (page/line-at geometry local)
            own (when panel-line (page/panel-line-origin files panel-line))
            in-proposed (when (and proposed (:heading? own)) (page/panel-line-origin (:files proposed) panel-line))
            proposed? (and (some? in-proposed) (not (:heading? in-proposed)))
            found {:id id :path path :namespace-id namespace-id}]
        (cond
          (> local-y (page/code-top geometry)) (assoc found :kind :name :line (:line (page/panel-line-origin files 0)))
          (or (nil? own) (and (:other-version? own) (not proposed?))) nil
          (and (:heading? own) (not proposed?)) (assoc found :kind :seam :line (:line own))
          :else (assoc found
                       :kind :code
                       :line (:line own)
                       :language-id language
                       :lines (slide/lines-of piece proposed?)
                       :proposed? proposed?
                       :origin (if proposed? in-proposed own)
                       :page (cond-> page-object proposed? (assoc :visual proposed))
                       :local local))))))

(defn- slide-pages [app]
  (when (pos? (get-in @(:state app) [:tour :slide] 0))
    (remove :leaving? (pages/all-pages (:page-layer (board/on-board app))))))

(defn- pick [app]
  (some #(hit-on app %) (slide-pages app)))

(defn refresh-hover!
  "Picks again only when the pointer or what it is over moved."
  [app]
  (let [{:keys [pointer selecting slide-hover]} @(:frame app)]
    (when (:moved? pointer)
      (let [hit (when (and (:inside? pointer) (not selecting)) (pick app))
            hover (when hit (select-keys hit [:kind :id :path :namespace-id :line :origin]))]
        (swap! (:frame app) #(-> %
                                 (assoc-in [:pointer :moved?] false)
                                 (assoc :slide-hover hover)
                                 (cond-> (not= hover slide-hover) (assoc :hover-since (js/performance.now)))))
        (inspect-view/refresh! app hit (= :code (:kind hit)))
        (when-not selecting
          (set! (.. (dom/find-in (:root (:hud app)) ".board-code") -style -cursor)
                (case (:kind hit)
                  :code (if (:name (:inspection @(:frame app))) "pointer" "text")
                  (:seam :name) "pointer"
                  "")))))))

(defn shown-hover
  "For the tooltip, once the pointer rests. Of code only its problems."
  [app now]
  (let [{:keys [pointer slide-hover hover-since]} @(:frame app)
        rested (- now (or hover-since now))
        problem-delay 350
        hint-delay 900
        problems (when (= :code (:kind slide-hover)) (seq (overlay/line-problems @(:state app) slide-hover)))]
    (when (:inside? pointer)
      (cond
        problems (when (> rested problem-delay) (assoc slide-hover :problems problems))
        (contains? #{:seam :name} (:kind slide-hover)) (when (> rested hint-delay) slide-hover)))))

;; Typing in the code

(defn- place-caret!
  "Shift extends the selection. The second press takes a word, the third a
  line."
  [app {:keys [id path page local lines proposed?]} shift? presses]
  (let [{:keys [editing] :as state} @(:state app)
        piece (slide/piece-of-page id)
        position (editing-view/text-position page local {:path path :lines lines} false)
        here? (= [piece path proposed?] [(:piece editing) (:path editing) (boolean (:proposed? editing))])]
    (dispatch! app (if (and shift? here?)
                     [:edit :place (kept-parts/within-part state position) true]
                     [:begin-on-slide {:piece piece :path path :proposed? proposed? :position position
                                       :select (case presses 1 nil 2 :word :line)}]))
    (typing/focus! (:input app))))

(defn- select-to-pointer! [app]
  (let [{:keys [editing] :as state} @(:state app)
        buffer (shown/edited-buffer state)
        page-object (pages/page-with-lines (:page-layer (board/on-board app)) (slide/edited-page-id state) (:proposed? editing))]
    (when (and buffer page-object)
      (let [local (pages/local-at-pixels page-object (:pointer @(:frame app)))
            position (editing-view/text-position page-object local buffer true)]
        (dispatch! app [:edit :place (kept-parts/within-part state position) true])))))

(defn- open-find!
  "With no caret on the slide, puts one where its code begins."
  [app options]
  (when-not (:editing @(:state app))
    (when-let [{:keys [id path line]} (some (fn [{:keys [id visual]}]
                                              (let [{:keys [path line]} (page/panel-line-origin (:files visual) 0)]
                                                (when (seq path) {:id id :path path :line line})))
                                            (sort-by :id (slide-pages app)))]
      (dispatch! app [:begin-on-slide {:piece (slide/piece-of-page id) :path path :position [(dec line) 0]}])))
  (when (:editing @(:state app))
    (dispatch! app [:open-find options])))

;; Pointer

(defn- look-up!
  "Its uses with Shift."
  [app {:keys [namespace-id] :as hit} ^js event]
  (when-let [named (inspect-view/name-place app hit)]
    (let [{:keys [x y]} (:pointer @(:frame app))]
      (dispatch! app [(if (.-shiftKey event) :list-references :jump-to-name)
                      (assoc named :namespace-id namespace-id :x x :y y)]))))

(defn- open-menu!
  "That of the page the code is on."
  [app {:keys [namespace-id path line]}]
  (let [{:keys [x y]} (:pointer @(:frame app))]
    (dispatch! app [:open-menu {:kind :page :id namespace-id :from :slide :line-pointed {:path path :line line} :x x :y y}])))

(defn- on-press
  "Code takes the caret at once. The rest waits for the button to come up."
  [app ^js event]
  (gestures/update-pointer! app event)
  (when (:menu @(:state app))
    (dispatch! app [:open-menu nil]))
  (when (zero? (.-button event))
    (let [{:keys [kind] :as hit} (pick app)
          presses (gestures/count-press! app event)
          typing? (and (= :code kind) (not (typing/inspect-key? event)))]
      (.setPointerCapture ^js (.-currentTarget event) (.-pointerId event))
      (swap! (:frame app) assoc :selecting typing? :pressed (when-not typing? hit))
      (when typing?
        (place-caret! app hit (.-shiftKey event) presses)))))

(defn- on-release [app ^js event]
  (gestures/update-pointer! app event)
  (let [{:keys [pressed]} @(:frame app)
        right-button 2
        menu? (= right-button (.-button event))
        {:keys [kind id namespace-id path line] :as hit} (when (or pressed menu?) (pick app))
        same-place? (apply = (map #(select-keys % [:kind :id :line :origin]) [pressed hit]))]
    (swap! (:frame app) dissoc :selecting :pressed)
    (cond
      (and hit menu?) (open-menu! app hit)
      (and hit same-place?) (case kind
                              :code (look-up! app hit event)
                              :seam (dispatch! app [:open-seam (slide/piece-of-page id) line])
                              :name (dispatch! app (if namespace-id
                                                     [:go-to-code {:namespace-id namespace-id :path path :line line}]
                                                     [:open-beside path line]))))))

(defn- on-move [app ^js event]
  (gestures/update-pointer! app event)
  (when (:selecting @(:frame app))
    (select-to-pointer! app)))

(defn- on-wheel [app ^js event]
  (.preventDefault event)
  (let [pixels (gestures/wheel-pixels event)]
    (when-not (hud/scroll-preview! (:hud app) pixels)
      (board/scroll! app pixels))))

;; Keyboard

(defn- on-key-down [app ^js event]
  (when-not (or (typing/uses-key? event) (.-ctrlKey event) (.-metaKey event) (.-altKey event))
    (let [button-numbered (fn [number] (nth (choices/buttons @(:state app)) (dec number) nil))
          handled (case (.-key event)
                    "ArrowLeft" (dispatch! app [:step-slide -1])
                    "ArrowRight" (dispatch! app [:step-slide 1])
                    "Home" (dispatch! app [:go-to-slide 0])
                    "ArrowUp" (dispatch! app [:change-tour -1])
                    "ArrowDown" (dispatch! app [:change-tour 1])
                    "PageUp" (board/scroll-screens! app -1)
                    "PageDown" (board/scroll-screens! app 1)
                    "Escape" (dispatch! app [:escape])
                    ("1" "2" "3" "4" "5" "6" "7" "8" "9")
                    (when-let [button (button-numbered (js/parseInt (.-key event)))]
                      (dispatch! app (:event button)))
                    ::unhandled)]
      (when-not (= ::unhandled handled)
        (.preventDefault event)))))

(defn attach! [app]
  (let [^js code-half (dom/find-in (:root (:hud app)) ".board-code")
        on-tour (fn [handle!] (fn [event] (when (tour-state/touring? @(:state app)) (handle! event))))]
    (.addEventListener code-half "pointerdown" #(on-press app %))
    ;; A press on code leaves the keyboard with the text area.
    (.addEventListener code-half "mousedown" (fn [^js event] (when (pick app) (.preventDefault event))))
    (.addEventListener code-half "contextmenu" #(.preventDefault ^js %))
    (.addEventListener code-half "pointermove" #(on-move app %))
    (.addEventListener code-half "pointerup" #(on-release app %))
    (.addEventListener code-half "pointercancel" #(swap! (:frame app) dissoc :selecting :pressed))
    (.addEventListener code-half "pointerleave" #(swap! (:frame app) update :pointer assoc :inside? false :moved? true))
    (.addEventListener code-half "wheel" #(on-wheel app %) #js {:passive false})
    (.addEventListener js/window "keydown" (on-tour #(gestures/on-find-keys app open-find! %)) true)
    (.addEventListener js/window "keydown" (on-tour #(on-key-down app %)))))
