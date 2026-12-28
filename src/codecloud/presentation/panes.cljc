(ns codecloud.presentation.panes
  "The dock of panes, on the right unless the UI is flipped."
  (:require [codecloud.collections :as collections]
            [codecloud.presentation.handling :refer [changed quietly remember]]))

(def dock-defaults
  ":weights are each pane's share of the height."
  {:width 360 :weights {} :minimized #{}})

(defn- dock-key
  "Each side has a dock of its own."
  [{:keys [ui-flipped?]}]
  (if ui-flipped? :left-dock :dock))

(defn shown-dock [state]
  (get state (dock-key state)))

(def ids
  "Top to bottom in the dock, which is also the order Escape closes them."
  [:views :arrange :coworkers :tours])

(defn open? [{:keys [open-panes]} pane]
  (contains? open-panes pane))

(defn opened
  "Whole, even when it was minimized."
  [state pane]
  (-> (assoc state :menu nil)
      (update :open-panes conj pane)
      (update-in [(dock-key state) :minimized] disj pane)))

(defn first-closed
  "Without the topmost open pane. nil when none is open."
  [{:keys [open-panes] :as state}]
  (when-let [pane (some open-panes ids)]
    (update state :open-panes disj pane)))

(defn- toggle-pane [state pane]
  (let [toggled (if (open? state pane)
                  (update (assoc state :menu nil) :open-panes disj pane)
                  (opened state pane))]
    (changed toggled (remember (dock-key toggled) (shown-dock toggled)))))

(defn dock-layout
  "Parts that aren't valid take their default."
  [layout]
  (let [{:keys [width weights minimized]} (when (map? layout) layout)
        narrowest 260
        widest 900]
    {:width (if (number? width) (collections/clamp narrowest widest width) (:width dock-defaults))
     :weights (into {} (filter (fn [[pane weight]] (and (keyword? pane) (number? weight) (pos? weight)))) (when (map? weights) weights))
     :minimized (into #{} (filter keyword?) (when (coll? minimized) minimized))}))

(defn- with-dock [change]
  (fn [state & arguments]
    (let [layout (dock-layout (apply change (shown-dock state) arguments))]
      (changed (assoc state (dock-key state) layout) (remember (dock-key state) layout)))))

(def handlers
  {:toggle-pane-minimized (with-dock (fn [layout pane]
                                       (update layout :minimized #(if (contains? % pane) (disj % pane) (conj % pane)))))
   :resize-dock (with-dock (fn [layout width] (assoc layout :width width)))
   :resize-panes (with-dock (fn [layout weights] (update layout :weights merge weights)))
   :toggle-pane toggle-pane
   :open-pane (quietly opened)})
