(ns codecloud.render.hud.arrange
  "The arrange panel, setting placement, headers, color layers, code
  colors, and spacing, and putting moved pages back."
  (:require [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.arranging :as arranging]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.dock :as dock]
            [codecloud.render.hud.swatches :as swatches]
            [codecloud.render.icons :as icons]))

(defn- spread->slider
  "Slider position for a spacing, logarithmic so halving and doubling
  take equal travel."
  [cloud-spread]
  (js/Math.log cloud-spread))

(defn- slider->spread [position]
  (js/Math.exp position))

(defn- option-buttons [dispatch options chosen-key event-kind]
  [:div.option-grid {:role "group"}
   (for [{option-key :key :keys [label description]} options]
     [:button.option {:class (when (= option-key chosen-key) "is-on")
                      :aria-pressed (str (= option-key chosen-key))
                      :title description
                      :on-click #(dispatch [event-kind option-key])}
      label])])

(defn- offers-headers?
  "True when the cloud holds pages the header modes place, worked out
  once a snapshot and kept in `cache`."
  [cache snapshot]
  (let [[cached-snapshot cached-answer] @cache]
    (if (identical? cached-snapshot snapshot)
      cached-answer
      (let [answer (pairing/offers-header-modes? snapshot)]
        (reset! cache [snapshot answer])
        answer))))

(defn- layer-row
  "A color layer's checkbox and preview."
  [dispatch contexts {layer-key :key :keys [label alone?] :as layer}]
  [:li
   [:label.layer-row {:title (when alone? "While on, it colors the pages by itself")}
    [:input.layer-toggle {:type "checkbox"
                          :data-layer (str layer-key)
                          :on-change #(dispatch [:toggle-color-layer layer-key])}]
    [:span.layer-name label]
    (swatches/preview layer (get contexts layer-key))]])

(defn- color-section
  "Color layer checkboxes, built-in first, then the cloud file's, whether
  Ctrl+Shift hides new code while Changes is on, and with folder clouds in
  view, whether they take their folders' colors."
  [dispatch {:keys [layer-registry layer-contexts arrangement]}]
  (let [cloud-file-layer? #(= "cloud" (namespace (:key %)))
        [built-in declared] ((juxt remove filter) cloud-file-layer? layer-registry)]
    [:section.arrange-section
     [:div.section-heading
      [:h3 "Color by"]
      [:button.text-button.default-layers {:on-click #(dispatch [:set-color-layers nil])} "Defaults"]]
     [:ul.layer-list (map #(layer-row dispatch layer-contexts %) built-in)]
     [:label.layer-row.tint-row.committed-row
      {:title "Holding Ctrl+Shift over a changed page shows it as last committed. Unchecked, its new code stays in view after the old."}
      [:input.committed-hides-new-toggle {:type "checkbox" :on-change #(dispatch [:toggle-committed-hides-new])}]
      [:span.layer-name "Ctrl+Shift hides new code"]]
     (when (seq declared)
       (list [:h4.layer-group "Cloud file"]
             [:ul.layer-list (map #(layer-row dispatch layer-contexts %) declared)]))
     (when (arrangement/shows-folder-clouds? arrangement)
       [:label.layer-row.tint-row
        [:input.cloud-tint-toggle {:type "checkbox" :on-change #(dispatch [:toggle-cloud-tint])}]
        [:span.layer-name "Tinted clouds"]])]))

(defn- show-layers!
  "Checks the boxes in place, so a toggled box keeps focus, shows whether
  Ctrl+Shift hides new code only while Changes is on, and offers Defaults
  while the layers differ from them."
  [^js root state]
  (let [enabled (into #{} (map str) (:active-layers state))]
    (doseq [^js toggle (array-seq (.querySelectorAll root ".layer-toggle"))]
      (set! (.-checked toggle) (contains? enabled (.getAttribute toggle "data-layer"))))
    (when-let [committed-row (dom/find-in root ".committed-row")]
      (dom/toggle-class! committed-row "is-hidden" (not (contains? (:active-layers state) :changes)))
      (set! (.-checked ^js (dom/find-in root ".committed-hides-new-toggle")) (:committed-hides-new? state)))
    (when-let [^js tint-toggle (dom/find-in root ".cloud-tint-toggle")]
      (set! (.-checked tint-toggle) (:tint-clouds? state)))
    (when-let [defaults-button (dom/find-in root ".default-layers")]
      (dom/toggle-class! defaults-button "is-hidden" (layer-coloring/colored-by-default? state)))))

(defn- code-section
  "The switch giving code the editor theme's colors."
  [dispatch]
  [:section.arrange-section
   [:h3 "Code"]
   [:label.layer-row.switch-row
    [:input.editor-colors-toggle {:type "checkbox" :on-change #(dispatch [:toggle-editor-colors])}]
    [:span.layer-name "Editor theme colors"]]
   [:p.arrange-note.editor-colors-missing "The editor theme's files could not be read."]])

(defn- show-code-colors!
  "Checks the editor colors switch in place, and notes when the theme
  could not be read while the switch is on."
  [^js root {:keys [settings editor-colors editor-colors-read?]}]
  (when-let [^js toggle (dom/find-in root ".editor-colors-toggle")]
    (set! (.-checked toggle) (true? (:editor-colors? settings))))
  (when-let [note (dom/find-in root ".editor-colors-missing")]
    (dom/toggle-class! note "is-hidden" (not (and (:editor-colors? settings) editor-colors-read? (nil? editor-colors))))))

(defn- spacing-section [dispatch]
  (let [{spread-least :least spread-most :most} arranging/spread-limits
        slider-step 0.01]
    [:section.arrange-section
     [:h3 [:label {:for "codecloud-spacing"} "Spacing"]]
     [:div.spacing-row
      [:span.spacing-end "Close ([)"]
      [:input#codecloud-spacing.spacing-slider {:type "range"
                                                :min (spread->slider spread-least)
                                                :max (spread->slider spread-most)
                                                :step slider-step}]
      [:span.spacing-end "Open (])"]]
     [:button.text-button.usual-spacing {:on-click #(dispatch [:set-spread 1])} "Usual spacing"]]))

(defn- arrange-content [dispatch {:keys [arrangement header-mode] :as state} headers?]
  (list
   [:header.panel-header
    [:h2 "Arrange"]
    (dock/minimize-button dispatch :arrange)
    [:button.icon-button {:aria-label "Close" :on-click #(dispatch [:toggle-arrange-panel])} icons/close]]
   [:section.arrange-section
    [:h3 "Place pages by"]
    (option-buttons dispatch arrangement/arrangements arrangement :set-arrangement)]
   (when headers?
     [:section.arrange-section
      [:h3 "Headers"]
      (option-buttons dispatch pairing/header-modes header-mode :set-header-mode)])
   (color-section dispatch state)
   (code-section dispatch)
   (spacing-section dispatch)
   [:section.arrange-section
    [:button.action-button.reset-arrangement-button {:title "Place pages by folder, with the usual colors and spacing"
                                                     :on-click #(dispatch [:reset-arrangement])}
     icons/put-back [:span "Reset to default"]]]))

(defn- attach-slider!
  "Previews spacing while the slider moves and keeps it on release."
  [^js root dispatch]
  (let [^js slider (dom/find-in root ".spacing-slider")
        chosen-spread #(slider->spread (js/parseFloat (.-value slider)))]
    (.addEventListener slider "input" #(dispatch [:preview-spread (chosen-spread)]))
    (.addEventListener slider "change" #(dispatch [:set-spread (chosen-spread)]))
    slider))

(defn- show-spread!
  "Moves the slider to `spread` unless already there, and offers the
  usual spacing when it differs."
  [^js root ^js slider cloud-spread]
  (let [position (spread->slider cloud-spread)
        tolerance 0.001]
    (when (> (js/Math.abs (- (js/parseFloat (.-value slider)) position)) tolerance)
      (set! (.-value slider) position))
    (.setAttribute slider "aria-valuetext" (str (.toFixed (* 100 cloud-spread) 0) " percent of the usual spacing"))
    (dom/toggle-class! (dom/find-in root ".usual-spacing") "is-hidden" (< (js/Math.abs (- cloud-spread 1)) tolerance))))

(def panel
  {:id :arrange
   :mount (fn [dispatch]
            (let [root (dom/element [:aside.hud-arrange {:aria-label "Arrange"}])]
              ;; The panel's own keys stay out of the cloud, except Escape, which closes it.
              (.addEventListener root "keydown" (fn [^js event]
                                                  (when-not (= "Escape" (.-key event))
                                                    (.stopPropagation event))))
              {:root root :dispatch dispatch :shown (atom nil) :slider (atom nil) :headers (atom nil)}))
   :update (fn [{:keys [root dispatch shown slider headers]} {:keys [arrange-open? arrangement header-mode
                                                                     layer-registry layer-contexts snapshot] cloud-spread :spread
                                                              :as state}]
             (dom/toggle-class! root "is-open" arrange-open?)
             (when arrange-open?
               (let [headers? (offers-headers? headers snapshot)
                     shown-key [arrangement header-mode headers? layer-registry layer-contexts]]
                 (when (not= shown-key @shown)
                   (reset! shown shown-key)
                   (dom/replace-children! root (arrange-content dispatch state headers?))
                   (reset! slider (attach-slider! root dispatch))))
               (show-layers! root state)
               (show-code-colors! root state)
               (set! (.-disabled (dom/find-in root ".reset-arrangement-button")) (arranging/arranged-by-default? state))
               (show-spread! root @slider cloud-spread)))})
