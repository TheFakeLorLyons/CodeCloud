(ns codecloud.presentation.panes
  "The dock of panes, on the right unless the UI is flipped."
  (:require [codecloud.presentation.handling :refer [changed quietly remember]]))

(def dock-defaults
  ":weights are each pane's share of the height."
  {:width 360 :weights {} :minimized #{}})

(defn- dock-key
  "Each side has a dock of its own."
  [{:keys [ui-flipped?]}]
  (if ui-flipped? :left-dock :dock))

(defn shown-dock [state]
  (get state (dock-key state)))

(def ^:private side-pane-paths
  {:views [:views-open?]
   :arrange [:arrange-open?]
   :coworkers [:presence :pane-open?]
   :assistant [:assistant :open?]})

(defn- with-side-pane [state pane open?]
  (cond-> (-> state (assoc :menu nil) (assoc-in (side-pane-paths pane) open?))
    open? (update-in [(dock-key state) :minimized] disj pane)))

(defn- side-pane-toggle [pane]
  (fn [state]
    (let [shown (with-side-pane state pane (not (get-in state (side-pane-paths pane))))]
      (changed shown (remember (dock-key shown) (shown-dock shown))))))

(defn dock-layout
  "Parts that aren't valid take their default."
  [layout]
  (let [{:keys [width weights minimized]} (when (map? layout) layout)
        narrowest 260
        widest 900]
    {:width (if (number? width) (max narrowest (min widest width)) (:width dock-defaults))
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
   :toggle-views-panel (side-pane-toggle :views)
   :toggle-arrange-panel (side-pane-toggle :arrange)
   :toggle-coworkers (side-pane-toggle :coworkers)
   :open-coworkers (quietly #(with-side-pane % :coworkers true))
   :toggle-assistant (side-pane-toggle :assistant)})
