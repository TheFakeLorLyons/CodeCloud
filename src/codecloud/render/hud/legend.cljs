(ns codecloud.render.hud.legend
  "What the colors, marks, and lines stand for, and the keys."
  (:require [codecloud.collections :as collections]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.scene :as scene]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.swatches :as swatches]
            [codecloud.render.hud.words :as words]
            [codecloud.render.icons :as icons]))

(defn- entry-dot
  "Opens the color chooser when there is a color to choose."
  [dispatch colors target label]
  (if target
    (swatches/choosable dispatch colors target label)
    (swatches/dot colors)))

(defn- layer-legend [dispatch {:keys [label kind legend]} context]
  (let [listed (legend context)]
    [:section.legend-layer
     [:h3 label]
     (if (= :heat kind)
       (let [{:keys [low high low-label high-label low-target high-target unclassified]} listed]
         (list
          [:div.legend-ramp
           (entry-dot dispatch low low-target (str label ", " low-label))
           [:span low-label] (swatches/ramp listed) [:span high-label]
           (entry-dot dispatch high high-target (str label ", " high-label))]
          (when unclassified
            [:ul.family-list [:li (swatches/dot unclassified) [:span "Unclassified"]]])))
       [:ul.family-list
        (for [{entry-label :label :keys [target] :as entry} listed]
          [:li (entry-dot dispatch entry target entry-label) [:span entry-label]])])]))

(defn- key-row [swatch text]
  [:div.legend-row [:dt swatch] [:dd text]])

(def ^:private quiet-edge-words
  "For the faint lines."
  {:alias "alias"
   :implicit "use without a require or include"
   :link "link"})

(defn- mark-rows
  "Cycles, import loops, and parse errors in view."
  [{:keys [totals]}]
  (list
   (when (pos? (:cycles totals 0))
     (key-row [:span.swatch.swatch-cycle "↻"] "Cyclic dependency"))
   (when (pos? (:cycle-warnings totals 0))
     (key-row [:span.swatch.swatch-loop "↻"] "Cyclic import its language allows"))
   (when (pos? (:parse-errors totals 0))
     (key-row [:span.swatch.swatch-parse-error "⚠"] "Parse error"))))

(defn- line-mark-rows
  "While the Changes layer is on and a page in view has changed lines."
  [{:keys [namespaces]} active-layers]
  (when (and (contains? active-layers :changes)
             (some #(pos? (get-in % [:metrics :changed-lines] 0)) (vals namespaces)))
    (for [[kind words] [[:added "Added lines"]
                        [:changed "Changed lines, deeper where they changed"]
                        [:removed "Removed lines: a seam, or shown by Ctrl+Shift"]]
          :let [color-key (get line-marks/color-keys kind)]]
      (key-row [:span.swatch.swatch-mark {:style {"--day-color" (palette/hex-of :day color-key)
                                                  "--night-color" (palette/hex-of :night color-key)}}]
               words))))

(defn- line-rows [snapshot active-layers]
  (let [edges (scene/drawn-edges snapshot)
        quiet? #(contains? scene/quiet-edge-kinds (:kind %))
        quiet-kinds (into #{} (comp (filter quiet?) (map :kind)) edges)]
    (list
     (when (some (complement quiet?) edges)
       (key-row [:span.swatch.swatch-line] "Dependency"))
     (when (seq quiet-kinds)
       (key-row [:span.swatch.swatch-line.is-quiet]
                (words/capitalized (collections/spoken-list (keep #(when (contains? quiet-kinds %) (quiet-edge-words %))
                                                                  [:alias :implicit :link])
                                                            "or"))))
     (when (some :into-declaration? edges)
       (key-row [:span.swatch.swatch-line.is-dashed] "Into a header or module interface"))
     (when (and (contains? active-layers :language) (some :cross-language? edges))
       (key-row [:span.swatch.swatch-line.is-heavy] "Between languages")))))

(def ^:private key-rows
  [["Drag" "Orbit"]
   ["Right-drag" "Pan"]
   ["Scroll" "Zoom, and into code to open it"]
   ["Click" "Bring closer, again to set back"]
   ["Click code" "Edit it there, Esc to stop"]
   ["Ctrl+S" "Save while editing"]
   ["Ctrl+Enter" "Evaluate the form at the caret"]
   ["Ctrl+Shift+Enter" "Evaluate the enclosing form"]
   ["Alt+Enter" "Evaluate the top-level form"]
   ["Ctrl+Alt+C Enter" "Load/evaluate current file"]
   ["Ctrl+Alt+C Shift+Enter" "Load/evaluate current file and its requires/dependencies"]
   ["Double-click" "Fly there"]
   ["Ctrl or Alt drag" "Move a page"]
   ["Ctrl+Shift over a changed page" "See it as last committed, with Changes on"]
   ["Ctrl+Shift+D over a changed page" "Keep its last commit beside it, column by column, or put it away"]
   ["Ctrl+Shift+D in history" "Keep the code now beside the page as it was"]
   ["Click a window" "Use it until the pointer leaves"]
   ["Ctrl+scroll on a cell" "Zoom that grid cell"]
   ["Drag a cell's tab" "Move it to another cell"]
   ["/" "Find"]
   ["N" "New file"]
   ["W" "Windows"]
   ["E" "The next environment"]
   ["M" "Code or names"]
   ["L" "Show or hide the dependency lines"]
   ["A" "Arrange"]
   ["V" "Views"]
   ["C" "Coworkers"]
   ["R" "REPL"]
   ["G" "Grid"]
   ["T" "Tours"]
   ["H" "Auto-hide the toolbars"]
   ["F" "Follow an agent, or stop following"]
   ["[ ]" "Spacing"]
   ["?" "Legend"]])

(defn- legend-content
  [dispatch {:keys [layer-registry layer-contexts active-layers lines-hidden?] snapshot :visible-snapshot}]
  (list
   [:header.panel-header
    [:h2 "Legend"]
    (icons/button "Close the legend (?)" icons/close #(dispatch [:toggle-legend]))]
   (when (seq layer-contexts)
     (let [coloring (layers/coloring-keys layer-registry active-layers)]
       (for [layer layer-registry
             :when (contains? coloring (:key layer))]
         (layer-legend dispatch layer (get layer-contexts (:key layer))))))
   [:dl.legend-marks
    (mark-rows snapshot)
    (line-mark-rows snapshot active-layers)
    (when-not lines-hidden? (line-rows snapshot active-layers))]
   [:table.legend-keys
    [:tbody (for [[gesture action] key-rows]
              [:tr [:th {:scope "row"} gesture] [:td action]])]]))

(def panel
  {:id :legend
   :mount (fn [_dispatch]
            {:root (dom/element [:aside.hud-legend {:aria-label "Legend"}])})
   :update (fn [{:keys [root dispatch shown]} {:keys [legend-open? active-layers visible-snapshot
                                                      layer-registry layer-contexts lines-hidden?]
                                               :as state}]
             (dom/toggle-class! root "is-open" legend-open?)
             (when legend-open?
               (dom/on-change! shown :content [active-layers visible-snapshot layer-registry layer-contexts lines-hidden?]
                               #(dom/replace-children! root (legend-content dispatch state)))))})
