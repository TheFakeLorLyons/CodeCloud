(ns codecloud.render.hud.pointer
  "The tooltip and the dive ring at the pointer. The ring takes the
  tooltip's place while it fills."
  (:require [clojure.string :as string]
            [codecloud.counting :as counting]
            [codecloud.model.source :as source]
            [codecloud.presentation.scene :as scene]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.words :as words]
            [codecloud.render.typing :as typing]))

(def ^:private ring-size 48)

(def ^:private ring-radius 20)

(def tooltip-panel
  {:id :tooltip
   :mount (fn [_dispatch] {:root (dom/element [:div.hud-tooltip {:role "tooltip"}])})
   :update (fn [_panel _state] nil)})

(def dive-panel
  {:id :dive
   :mount (fn [_dispatch]
            (let [middle (/ ring-size 2)]
              {:root (dom/element
                      [:div.hud-dive
                       [:svg {:viewBox (str "0 0 " ring-size " " ring-size) :width ring-size :height ring-size
                              :aria-hidden "true"}
                        [:circle.dive-track {:cx middle :cy middle :r ring-radius}]
                        [:circle.dive-fill {:cx middle :cy middle :r ring-radius}]]
                       [:span.dive-label "Keep scrolling to open in the editor"]])}))
   :update (fn [_panel _state] nil)})

(defn- problem-line [{:keys [severity message source code]}]
  (let [reporter (string/join " " (remove string/blank? [source (when code (str "(" code ")"))]))]
    [:span {:class ["tooltip-problem" (str "is-" (name (or severity :information)))]}
     [:span.tooltip-problem-message message]
     (when (seq reporter) [:span.tooltip-problem-source reporter])]))

(defn- tooltip-content [{:keys [kind node path origin folder rank ranked-by moved? unit-words editable? history? problems
                                part place namespace-id]
                         model-source :source}]
  (case kind
    :namespace (let [{:keys [metrics parse-error?]} node]
                 (list [:strong (words/name-heading (scene/label-parts node))]
                       (when rank [:span.tooltip-rank (str "#" rank " in " ranked-by)])
                       [:span (str (counting/counted (:lines metrics) "line" "lines") ", "
                                   (counting/counted (:functions metrics) "function" "functions") ", used "
                                   (counting/counted (:references metrics) "time" "times") " elsewhere")]
                       (when (pos? (:complection metrics 0))
                         [:span (str (words/points (:complection metrics)) " of complection")])
                       (cond
                         (scene/cyclic? node) [:span.tooltip-cycle "↻ Cyclic dependency"]
                         (scene/looped? node) [:span.tooltip-loop "↻ Cyclic import"])
                       (when parse-error? [:span.tooltip-parse-error "⚠ Parse error"])
                       [:span.tooltip-hint (if moved?
                                             "Click to bring closer, right-click to put back"
                                             "Click to bring closer")]))
    :code (if (seq problems)
            (let [most-listed 4]
              (list* [:strong (str (source/file-name (:path origin)) ", line " (:line origin))]
                     (concat (map problem-line (take most-listed problems))
                             (when (> (count problems) most-listed)
                               [[:span.tooltip-hint (str "and " (- (count problems) most-listed) " more")]]))))
            (list [:strong (str (source/file-name (:path origin)) ", line " (:line origin))]
                  [:span.tooltip-hint (cond
                                        history? "Scroll in to open this version in the editor"
                                        editable? "Click to edit here, or scroll in to open in the editor"
                                        :else "Scroll in to open in the editor")]
                  (let [mac? (typing/mac?)
                        key-name (if mac? "Cmd" "Ctrl")
                        alt-name (if mac? "Option" "Alt")]
                    [:span.tooltip-hint (str "Hold " key-name " over a name to see its definition, "
                                             key-name "-click to go there" (when history? " as it is now") ", and " alt-name "+Left to come back")])))
    :seam (list [:span.tooltip-hint "Click to show the lines left out here"])
    :name (list [:strong path]
                [:span.tooltip-hint (if namespace-id
                                      "Click to go to it in the cloud, right-click for more"
                                      "Click to open the file beside CodeCloud, since the cloud leaves it out")])
    :folder (list [:strong (words/name-heading folder)]
                  [:span (let [[singular plural] (or unit-words ["namespace" "namespaces"])]
                           (counting/counted (count (:member-ids folder)) singular plural))]
                  [:span.tooltip-hint "Click to bring closer"])
    :part (list [:strong (:name part)]
                (when place [:span (str "Made at " (source/file-name (:path place)) ", line " (:line place))])
                [:span.tooltip-hint (if place
                                      "Click to mark the lines that made it, double-click to bring them here"
                                      (str "Of " (source/file-name model-source)))])
    nil))

(defn place-beside-pointer!
  "On whichever side keeps it in the window."
  [^js overlay [pointer-x pointer-y] [width height]]
  (let [gap 16
        margin 8
        left (if (> (+ pointer-x gap width) (- (.-innerWidth js/window) margin))
               (- pointer-x gap width)
               (+ pointer-x gap))
        top (if (> (+ pointer-y gap height) (- (.-innerHeight js/window) margin))
              (- pointer-y gap height)
              (+ pointer-y gap))]
    (set! (.. overlay -style -transform) (str "translate(" (max margin left) "px," (max margin top) "px)"))))

(defn- fill-ring! [^js dive [pointer-x pointer-y] dive-pressure]
  (let [middle (/ ring-size 2)
        circumference (* 2 js/Math.PI ring-radius)]
    (set! (.. dive -style -transform) (str "translate(" (- pointer-x middle) "px," (- pointer-y middle) "px)"))
    (.setAttribute (dom/find-in dive ".dive-fill") "stroke-dasharray"
                   (str (* dive-pressure circumference) " " circumference))))

(defn update-overlays!
  "Rebuilds the tooltip only when its subject changes."
  [{tooltip :root tooltip-shown :shown} {dive :root} {:keys [pointer hover dive-pressure editing? menu-open? inspecting?]}]
  (let [least-shown-pressure 0.02
        diving? (> dive-pressure least-shown-pressure)
        described (when-not (or diving? menu-open? inspecting? (and editing? (empty? (:problems hover)))) hover)]
    (when (not= described (:described @tooltip-shown))
      (dom/replace-children! tooltip (some-> described tooltip-content))
      (dom/toggle-class! tooltip "is-open" (some? described))
      (reset! tooltip-shown {:described described :size [(.-offsetWidth tooltip) (.-offsetHeight tooltip)]}))
    (when described
      (place-beside-pointer! tooltip pointer (:size @tooltip-shown)))
    (dom/toggle-class! dive "is-open" diving?)
    (when diving?
      (fill-ring! dive pointer dive-pressure))))
