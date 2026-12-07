(ns codecloud.presentation.panes
  "The dock on the right side of the view, its layout, which the host
  remembers, and which of its panes show."
  (:require [codecloud.presentation.handling :refer [changed quietly remember]]))

(def dock-defaults
  "The dock's layout before the viewer changes it, its width in pixels,
  each pane's share of its height, and the panes minimized to their
  headers."
  {:width 360 :weights {} :minimized #{}})

(def ^:private side-pane-paths
  "Where the state says whether each pane of the dock on the right side
  of the view shows."
  {:views [:views-open?]
   :arrange [:arrange-open?]
   :coworkers [:presence :pane-open?]
   :assistant [:assistant :open?]})

(defn- with-side-pane
  "The state showing side pane `pane` when `open?`, beside any other pane
  open in the dock, and expanded, with any menu closed."
  [state pane open?]
  (cond-> (-> state (assoc :menu nil) (assoc-in (side-pane-paths pane) open?))
    open? (update-in [:dock :minimized] disj pane)))

(defn- side-pane-toggle [pane]
  (fn [state]
    (let [shown (with-side-pane state pane (not (get-in state (side-pane-paths pane))))]
      (changed shown (remember :dock (:dock shown))))))

(defn dock-layout
  "`layout` read back as the dock's {:width :weights :minimized}, a part
  that does not read as such taking its default."
  [layout]
  (let [{:keys [width weights minimized]} (when (map? layout) layout)
        narrowest 260
        widest 900]
    {:width (if (number? width) (max narrowest (min widest width)) (:width dock-defaults))
     :weights (into {} (filter (fn [[pane weight]] (and (keyword? pane) (number? weight) (pos? weight)))) (when (map? weights) weights))
     :minimized (into #{} (filter keyword?) (when (coll? minimized) minimized))}))

(defn- with-dock
  "A handler changing the dock's layout with `change`, of the layout and
  the event's arguments, and remembering it."
  [change]
  (fn [state & arguments]
    (let [layout (dock-layout (apply change (:dock state) arguments))]
      (changed (assoc state :dock layout) (remember :dock layout)))))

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
