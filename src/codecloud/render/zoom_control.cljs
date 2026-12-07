(ns codecloud.render.zoom-control
  "The control in a grid cell's header that sets how large the cell draws
  what it shows, with a step smaller, a slider, a step larger, and the
  percent typed in. Built once and kept in step with the zoom in place, so
  a drag or the typing keeps its focus."
  (:require [clojure.string :as string]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]))

(defn- typed-percent
  "The percent typed in `input`, or nil when it reads as no number."
  [^js input]
  (let [typed (js/parseFloat (string/replace (.-value input) "%" ""))]
    (when-not (js/isNaN typed) typed)))

(defn- choose-typed!
  "Sets the zoom typed in `input`, or shows the zoom again when the text
  reads as no number."
  [^js input dispatch {:keys [on-set]} shown-percent]
  (if-let [typed (typed-percent input)]
    (let [chosen (zoom/bounded-percent typed)]
      (set! (.-value input) (str chosen))
      (dispatch (on-set chosen)))
    (set! (.-value input) (str shown-percent))))

(defn element
  "The control named `label`. `on-step`, `on-slide`, and `on-set` make the
  events for a step of the buttons, a slider moving, and a zoom chosen, the
  last two given a percent of the editor's size."
  [dispatch label {:keys [on-step on-slide on-set] :as events}]
  (let [{:keys [least usual most]} zoom/magnification-percents
        slider-step 5
        slid-percent (fn [^js event] (js/parseFloat (.. event -target -value)))
        shown-percent (fn [^js input] (.getAttribute (.closest input ".zoom-control") "data-percent"))]
    [:div.zoom-control {:role "group" :aria-label label}
     [:button.zoom-step.zoom-out {:type "button" :title "Smaller (Ctrl+wheel)" :aria-label (str label ", smaller")
                                  :on-click #(dispatch (on-step -1))}
      icons/minus]
     [:input.zoom-slider {:type "range" :min least :max most :step slider-step
                          :title (str "Double-click for " usual "%") :aria-label label
                          :on-input #(dispatch (on-slide (slid-percent %)))
                          :on-change #(dispatch (on-set (slid-percent %)))
                          :on-dblclick #(dispatch (on-set usual))}]
     [:button.zoom-step.zoom-in {:type "button" :title "Larger (Ctrl+wheel)" :aria-label (str label ", larger")
                                 :on-click #(dispatch (on-step 1))}
      icons/plus]
     [:label.zoom-typed
      [:input.zoom-input {:type "text" :inputmode "numeric" :autocomplete "off" :spellcheck "false"
                          :aria-label (str label " in percent")
                          :on-keydown (fn [^js event]
                                        ;; Digits and signs typed here are
                                        ;; the zoom's, never the cloud's keys.
                                        (.stopPropagation event)
                                        (case (.-key event)
                                          "Enter" (do (.preventDefault event)
                                                      (choose-typed! (.-target event) dispatch events
                                                                     (shown-percent (.-target event))))
                                          "Escape" (let [^js input (.-target event)]
                                                     (set! (.-value input) (shown-percent input))
                                                     (.blur input))
                                          nil))
                          :on-change #(choose-typed! (.-target %) dispatch events (shown-percent (.-target %)))}]
      [:span.zoom-unit "%"]]]))

(defn show!
  "Brings the control at `root` in line with `percent`, leaving the
  slider while it is dragged and the box while it is typed in."
  [^js root percent]
  (when root
    (let [{:keys [least most]} zoom/magnification-percents
          ^js slider (dom/find-in root ".zoom-slider")
          ^js input (dom/find-in root ".zoom-input")
          typing? (identical? input (.-activeElement js/document))]
      (.setAttribute root "data-percent" (str percent))
      (when (not= percent (js/parseFloat (.-value slider)))
        (set! (.-value slider) percent))
      (.setAttribute slider "aria-valuetext" (str percent " percent of the editor's size"))
      (when-not typing?
        (set! (.-value input) (str percent)))
      (set! (.-disabled (dom/find-in root ".zoom-out")) (<= percent least))
      (set! (.-disabled (dom/find-in root ".zoom-in")) (>= percent most)))))
