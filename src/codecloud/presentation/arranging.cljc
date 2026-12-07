(ns codecloud.presentation.arranging
  "Arranging the cloud from the Arrange pane, which sets how pages stand,
  where folder headers sit, which color layers show, and the spacing."
  (:require [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.handling :refer [changed quietly remember remembered remembered-toggle unchanged]]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.shown :as shown]))

(defn arranged-by-default?
  "True when the cloud is arranged, colored, spaced, and placed the usual
  way, so the Arrange pane has nothing to reset."
  [{:keys [arrangement header-mode moved-pages] cloud-spread :spread :as state}]
  (let [spread-tolerance 0.01]
    (and (= :folders arrangement)
         (= :beside header-mode)
         (layer-coloring/colored-by-default? state)
         (<= (Math/abs (- cloud-spread 1)) spread-tolerance)
         (empty? moved-pages))))

(def spread-limits
  "Least and greatest spacing, as a multiple of the layout's own."
  {:least 0.4 :most 3.0})

(defn bounded-spread [cloud-spread]
  (let [{:keys [least most]} spread-limits]
    (max least (min most (if (number? cloud-spread) cloud-spread 1.0)))))

(defn- set-arrangement [state arrangement-key]
  (let [chosen (:key (arrangement/arrangement arrangement-key))]
    (if (= chosen (:arrangement state))
      (unchanged state)
      (let [[settled lift-effects] (shown/set-down-everything (assoc state :arrangement chosen :moved-pages {} :menu nil))]
        (apply changed settled (remember :arrangement chosen) (conj lift-effects [:refit]))))))

(defn- set-header-mode
  "Puts header pages beside their sources, on their own, or out of the
  cloud, remembering the choice."
  [state mode-key]
  (let [chosen (pairing/header-mode mode-key)]
    (if (= chosen (:header-mode state))
      (unchanged state)
      (let [[settled lift-effects] (shown/settle-lifts (shown/with-visibility (assoc state :header-mode chosen :menu nil)))]
        (apply changed settled (remember :header-mode chosen) (conj lift-effects [:refit]))))))

(defn- choose-layers [state chosen]
  (changed (layer-coloring/recolored (assoc state :color-layers chosen) false) (remember :color-layers chosen)))

(defn- toggle-color-layer [state layer-key]
  (let [enabled (layer-coloring/enabled-layers state)
        toggled (if (contains? enabled layer-key) (disj enabled layer-key) (conj enabled layer-key))]
    (choose-layers state (into [] (comp (map :key) (filter toggled)) (:layer-registry state)))))

(defn- with-chosen-color
  "The state recolored with `colors` chosen for `target`, [layer-key
  entry], or with the choice undone when `colors` is nil."
  [state [layer-key entry] colors]
  (let [overrides (if colors
                    (assoc-in (:color-overrides state) [layer-key entry] colors)
                    (let [remaining (dissoc (get-in state [:color-overrides layer-key]) entry)]
                      (if (seq remaining)
                        (assoc (:color-overrides state) layer-key remaining)
                        (dissoc (:color-overrides state) layer-key))))]
    (layer-coloring/recolored (assoc state :color-overrides overrides) true)))

(defn- choose-color [state target colors]
  (let [chosen (with-chosen-color state target colors)]
    (changed chosen (remember :color-overrides (:color-overrides chosen)))))

(def ^:private set-spread
  (remembered :spread [:spread] (fn [_state cloud-spread] (bounded-spread cloud-spread))))

(defn- then-handle
  "The outcome of `handler` on the state `outcome` leaves, its effects
  after those `outcome` holds."
  [{:keys [state effects]} handler & arguments]
  (update (apply handler state arguments) :effects #(into effects %)))

(defn- reset-arrangement
  "Puts back everything the Arrange pane changes, so pages stand by
  folder, headers beside their sources, colors as they start, the
  spacing usual, and no page where a hand moved it."
  [state]
  (-> (unchanged (assoc state :moved-pages {} :menu nil))
      (then-handle set-arrangement :folders)
      (then-handle set-header-mode :beside)
      (then-handle choose-layers nil)
      (then-handle set-spread 1.0)
      (update :effects (comp vec distinct))))

(def handlers
  {:set-arrangement set-arrangement
   :set-header-mode set-header-mode
   :toggle-color-layer toggle-color-layer
   :set-color-layers (fn [state layer-keys] (choose-layers state (some-> layer-keys vec)))
   :toggle-cloud-tint (remembered-toggle :tint-clouds? [:tint-clouds?])
   :open-color-chooser (quietly (fn [state chooser] (assoc state :color-chooser chooser :menu nil)))
   :close-color-chooser (quietly #(assoc % :color-chooser nil))
   :preview-color (quietly with-chosen-color)
   :choose-color choose-color
   :reset-color (fn [state target] (choose-color state target nil))
   :toggle-totals (remembered-toggle :totals-open? [:totals-open?])
   :toggle-title-summary (remembered-toggle :title-summary-hidden? [:title-summary-hidden?])
   :toggle-auto-hide-bars (remembered-toggle :auto-hide-bars? [:auto-hide-bars?])
   :preview-spread (quietly (fn [state cloud-spread] (assoc state :spread (bounded-spread cloud-spread))))
   :set-spread set-spread
   :step-spread (fn [state direction]
                  (let [step-ratio 1.25]
                    (set-spread state (* (:spread state) (Math/pow step-ratio direction)))))
   :move-page (quietly (fn [state namespace-id offset] (assoc-in state [:moved-pages namespace-id] offset)))
   :put-back (quietly (fn [state namespace-id] (-> state (update :moved-pages dissoc namespace-id) (assoc :menu nil))))
   :reset-page-positions (quietly #(assoc % :moved-pages {} :menu nil))
   :reset-arrangement reset-arrangement})
