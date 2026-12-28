(ns codecloud.render.hud.dock
  "The dock at the side. Panes minimize to their headers and share the
  height by weights, set by dragging between them. A side pane is listed in
  panes/ids, starts with a pane-header, and draws only while it is open."
  (:require [codecloud.presentation.panes :as panes]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]))

(def pane-ids
  "Top to bottom."
  (into [:inspector] panes/ids))

(defn pane-header
  "`actions` are buttons of the pane's own."
  [dispatch pane title & actions]
  [:header.panel-header
   [:h2 title]
   actions
   (icons/button "Minimize or expand" icons/chevron-up #(dispatch [:toggle-pane-minimized pane]) {:class "pane-minimize"})
   (icons/button "Close" icons/close #(dispatch [:toggle-pane pane]) {:aria-label (str "Close " title)})])

(defn- expanded-slots
  "[[pane-id slot]]."
  [slots]
  (filter (fn [[_pane ^js slot]]
            (and (.contains (.-classList slot) "is-shown") (not (.contains (.-classList slot) "is-minimized"))))
          (map (juxt identity slots) pane-ids)))

(defn- height-of [^js element]
  (.-height (.getBoundingClientRect element)))

(defn- start-width-drag! [{:keys [^js root dispatch dragging?]} event]
  (let [start-width (.-width (.getBoundingClientRect root))
        narrowest 260
        outward (if (.closest root ".is-flipped") 1 -1)
        width-at (fn [dx] (max narrowest (min (- js/window.innerWidth 32) (+ start-width (* outward dx)))))
        last-width (atom start-width)]
    (reset! dragging? true)
    (dom/follow-drag! event
                  (fn [dx _dy]
                    (reset! last-width (width-at dx))
                    (.setProperty (.-style root) "--dock-width" (str @last-width "px")))
                  (fn []
                    (reset! dragging? false)
                    (dispatch [:resize-dock (js/Math.round @last-width)])))))

(defn- start-height-drag!
  "Moves the border above `pane`."
  [{:keys [slots dispatch dragging?]} pane event]
  (let [shown (vec (expanded-slots slots))
        index (first (keep-indexed (fn [position [shown-pane]] (when (= pane shown-pane) position)) shown))]
    (when (and index (pos? index))
      (let [lowest 80
            heights (atom (into {} (map (fn [[shown-pane slot]] [shown-pane (height-of slot)])) shown))
            [above-pane ^js above-slot] (nth shown (dec index))
            ^js below-slot (get slots pane)
            pair-height (+ (get @heights above-pane) (get @heights pane))
            start-above (get @heights above-pane)]
        (reset! dragging? true)
        (doseq [[shown-pane ^js slot] shown]
          (.setProperty (.-style slot) "--pane-weight" (str (get @heights shown-pane))))
        (dom/follow-drag! event
                      (fn [_dx dy]
                        (let [above (max lowest (min (- pair-height lowest) (+ start-above dy)))]
                          (swap! heights assoc above-pane above pane (- pair-height above))
                          (.setProperty (.-style above-slot) "--pane-weight" (str above))
                          (.setProperty (.-style below-slot) "--pane-weight" (str (- pair-height above)))))
                      (fn []
                        (reset! dragging? false)
                        (dispatch [:resize-panes (into {} (map (fn [[shown-pane height]] [shown-pane (js/Math.round height)]))
                                                       @heights)])))))))

(defn create-dock [dispatch]
  (let [^js root (dom/element [:div.hud-dock [:div.dock-resize {:aria-hidden "true"}]])
        slots (into {}
                    (map (fn [pane]
                           (let [^js slot (dom/element [:div.dock-slot {:data-pane (name pane)}
                                                        [:div.pane-resize {:aria-hidden "true"}]])]
                             (.appendChild root slot)
                             [pane slot])))
                    pane-ids)
        dock {:root root :slots slots :dispatch dispatch :dragging? (atom false)}]
    (.addEventListener (dom/find-in root ".dock-resize") "pointerdown" #(start-width-drag! dock %))
    (doseq [[pane ^js slot] slots]
      (.addEventListener (dom/find-in slot ".pane-resize") "pointerdown" #(start-height-drag! dock pane %)))
    dock))

(defn add-pane! [{:keys [slots]} pane ^js pane-root]
  (.add (.-classList pane-root) "dock-pane")
  (.appendChild (get slots pane) pane-root))

(defn update-dock!
  "The inspector opens and minimizes by itself."
  [{:keys [^js root slots dragging?]} state]
  (let [{:keys [width weights minimized]} (panes/shown-dock state)
        ;; A pane's share before the viewer sets one, in pixels as dragged
        ;; shares are.
        default-weight 300]
    (when-not @dragging?
      (.setProperty (.-style root) "--dock-width" (str width "px")))
    (doseq [[pane ^js slot] slots
            :let [^js pane-root (.-lastElementChild slot)
                  inspector-is? (when (= :inspector pane) #(.contains (.-classList pane-root) %))
                  minimized? (if inspector-is? (inspector-is? "is-minimized") (contains? minimized pane))]]
      (when-not inspector-is?
        (dom/toggle-class! pane-root "is-minimized" minimized?))
      (dom/toggle-class! slot "is-shown" (if inspector-is? (inspector-is? "is-open") (panes/open? state pane)))
      (dom/toggle-class! slot "is-minimized" minimized?)
      (when-not @dragging?
        (.setProperty (.-style slot) "--pane-weight" (str (get weights pane default-weight)))))
    (let [expanded (map first (expanded-slots slots))
          resizable (set (rest expanded))]
      (doseq [[pane ^js slot] slots]
        (dom/toggle-class! slot "has-resize" (contains? resizable pane)))
      (dom/toggle-class! root "has-expanded" (seq expanded)))))
