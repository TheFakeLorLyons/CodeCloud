(ns codecloud.render.hud.title
  "The title block: the cloud's name, the snapshot, totals, any unusual
  arrangement, layers, or filter, the jump trail's steps, and the agent
  followed."
  (:require [clojure.string :as string]
            [codecloud.counting :as counting]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.jump-trail :as jump-trail]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.wording :as wording]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.words :as words]
            [codecloud.render.icons :as icons]
            [codecloud.render.typing :as typing]))

(defn- language-rows
  "[label pages lines] for each language of a snapshot, most pages first."
  [snapshot]
  (->> (vals (:namespaces snapshot))
       (group-by page/language-of)
       (map (fn [[language-id nodes]]
              [(:label (catalog/language language-id))
               (count nodes)
               (reduce + 0 (map #(get-in % [:metrics :lines] 0) nodes))]))
       (sort-by (fn [[label page-count]] [(- page-count) label]))))

(defn- totals-table
  "Pages and lines for each language, with a sum when there are several,
  then the cycles, import loops, and parse errors present."
  [{:keys [totals] :as snapshot}]
  (let [[_ plural] (wording/unit-words snapshot)
        rows (language-rows snapshot)
        row (fn [label & cells] [:tr [:th {:scope "row"} label] (map (fn [cell] [:td cell]) cells)])
        counted-row (fn [label value] (when (pos? (or value 0)) (row label (counting/grouped-digits value) "")))]
    [:table.totals-table
     [:thead [:tr [:td] [:th {:scope "col"} (words/capitalized plural)] [:th {:scope "col"} "Lines"]]]
     [:tbody
      (for [[label page-count line-count] rows]
        (row label (counting/grouped-digits page-count) (counting/grouped-digits line-count)))]
     (when (> (count rows) 1)
       [:tbody.totals-sum
        (row "All" (counting/grouped-digits (count (:namespaces snapshot))) (counting/grouped-digits (:lines totals)))])
     [:tbody.totals-problems
      (counted-row "Cyclic dependencies" (:cycles totals))
      (counted-row "Cyclic imports" (:cycle-warnings totals))
      (counted-row "Parse errors" (:parse-errors totals))]]))

(defn- arrangement-caption
  "Placement and color layers joined with plus signs when either differs
  from the usual, or nil."
  [{:keys [arrangement layer-registry active-layers] :as state}]
  (let [placement (when-not (= :folders arrangement) (:label (arrangement/arrangement arrangement)))
        colors (when-not (layer-coloring/colored-by-default? state)
                 (let [coloring (layers/coloring-keys layer-registry active-layers)
                       labels (keep #(when (contains? coloring (:key %)) (:label %)) layer-registry)]
                   (if (seq labels) (string/join " + " labels) "Gray")))]
    (when (or placement colors)
      (string/join ", " (remove nil? [placement colors])))))

(defn- place-description
  "A place on the trail of jumps in words, the definition holding it with
  its file and line, or the file and line alone."
  [{definition-name :name :keys [path line]}]
  (str (when definition-name (str definition-name " in ")) (source/file-name path) ", line " line))

(defn- show-trail!
  "Shows the steps back and forward along the trail of jumps, each named
  for the place it goes to, and hides the trail while no step is there to
  take."
  [^js root trail]
  (let [back (jump-trail/back-place trail)
        forward (jump-trail/forward-place trail)
        alt-name (if (typing/mac?) "Option" "Alt")
        show-step! (fn [selector place words arrow-name]
                     (let [^js button (dom/find-in root selector)]
                       (dom/toggle-class! button "is-hidden" (nil? place))
                       (when place
                         (dom/set-text! (dom/find-in button ".trail-name")
                                        (or (:label place) (:name place) (str (source/file-name (:path place)) ":" (:line place))))
                         (.setAttribute button "title" (str words " " (or (:description place) (place-description place))
                                                            " (" alt-name "+" arrow-name ")")))))]
    (dom/toggle-class! (dom/find-in root ".jump-trail") "is-open" (boolean (or back forward)))
    (show-step! ".trail-back" back "Back to" "Left")
    (show-step! ".trail-forward" forward "Forward to" "Right")))

(defn- publish-bottom!
  "Tells the stylesheet where the title ends in its place, whether or not
  it has slid away to hide, so the legend and the grid below it leave the
  title, its totals, and its filter in view."
  [^js root]
  (.setProperty (.-style (.-documentElement js/document)) "--title-bottom"
                (str (js/Math.ceil (+ (.-offsetTop root) (.-offsetHeight root))) "px")))

(def panel
  {:id :title
   :mount (fn [dispatch]
            (let [root (dom/element
                        [:header.hud-title
                         [:h1.cloud-name "CodeCloud"]
                         [:p.snapshot-caption ""]
                         [:button.arrangement-caption {:title "Arrange the cloud (A)"
                                                       :on-click #(dispatch [:toggle-arrange-panel])}]
                         [:button.totals-toggle {:aria-expanded "false" :on-click #(dispatch [:toggle-totals])}
                          icons/disclosure [:span "Totals"]]
                         [:div.totals ""]
                         [:div.filter-chip
                          [:span.filter-text ""]
                          [:button.text-button {:on-click #(dispatch [:clear-filter])} "Show everything"]]
                         [:div.following-chip {:role "status"}
                          [:span.following-words ""]
                          [:button.text-button.following-connect {:type "button" :on-click #(dispatch [:connect-agent])}
                           "Connect an agent"]
                          [:button.text-button {:type "button" :on-click #(dispatch [:stop-following])} "Stop"]]
                         [:div.jump-trail {:role "group" :aria-label "Jumps to definitions"}
                          [:button.trail-step.trail-back {:type "button" :on-click #(dispatch [:go-back])}
                           icons/go-back [:span.trail-name ""]]
                          [:button.trail-step.trail-forward {:type "button" :on-click #(dispatch [:go-forward])}
                           [:span.trail-name ""] icons/go-forward]]])]
              (.observe (js/ResizeObserver. #(publish-bottom! root)) root)
              {:root root :shown (atom nil) :shown-trail (atom nil)}))
   :update (fn [{:keys [root shown shown-trail]}
                {:keys [cloud-name view-filter totals-open? title-summary-hidden? jump-trail presence] snapshot :visible-snapshot
                 :as state}]
             (when (not= jump-trail @shown-trail)
               (reset! shown-trail jump-trail)
               (show-trail! root jump-trail))
             (dom/set-text! (dom/find-in root ".cloud-name") (or cloud-name "CodeCloud"))
             (dom/set-text! (dom/find-in root ".snapshot-caption") (words/snapshot-caption state))
             (let [caption (arrangement-caption state)
                   caption-button (dom/find-in root ".arrangement-caption")]
               (dom/toggle-class! caption-button "is-hidden" (nil? caption))
               (dom/set-text! caption-button (or caption "")))
             (let [toggle (dom/find-in root ".totals-toggle")
                   totals (dom/find-in root ".totals")
                   open? (boolean (and totals-open? (:totals snapshot) (not title-summary-hidden?)))]
               (dom/toggle-class! toggle "is-hidden" (or title-summary-hidden? (nil? (:totals snapshot))))
               (dom/toggle-class! toggle "is-open" open?)
               (.setAttribute toggle "aria-expanded" (str open?))
               (dom/toggle-class! totals "is-open" open?)
               (when (and open? (not= snapshot @shown))
                 (reset! shown snapshot)
                 (dom/replace-children! totals (totals-table snapshot))))
             (let [description (when-not title-summary-hidden? (visibility/describe view-filter))]
               (dom/toggle-class! (dom/find-in root ".filter-chip") "is-open" (some? description))
               (dom/set-text! (dom/find-in root ".filter-text") (or description "")))
             (let [chip (dom/find-in root ".following-chip")
                   following-words (presence-state/chip-words presence)]
               (dom/toggle-class! chip "is-open" (some? following-words))
               (dom/toggle-class! chip "is-overdue" (presence-state/overdue? presence))
               (dom/set-text! (dom/find-in chip ".following-words") (or following-words ""))))})
