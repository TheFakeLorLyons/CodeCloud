(ns codecloud.render.hud.timeline
  "The history along the bottom."
  (:require [codecloud.counting :as counting]
            [codecloud.presentation.shown :as shown-pages]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.words :as words]
            [codecloud.render.icons :as icons]))

(defn- commit-tooltip-text [{:keys [subject author] committed-at :time}]
  (str subject "\n" author ", " (counting/ago (js/Date.now) committed-at)))

(defn- commit-ticks [dispatch commits]
  (let [commit-count (count commits)]
    (map-indexed (fn [index {:keys [sha] :as commit}]
                   [:button.timeline-tick {:data-sha sha
                                           :title (commit-tooltip-text commit)
                                           :aria-label (str "Commit " (:subject commit))
                                           :style {:left (str (* 100 (/ (inc index) (inc commit-count))) "%")}
                                           :on-click #(dispatch [:select-snapshot sha])}])
                 (reverse commits))))

(defn- click-nearest!
  "For a click on the bar between its ticks, which are only pixels wide."
  [^js track ^js event]
  (when-not (.closest (.-target event) "button")
    (let [distance (fn [^js button]
                     (let [^js box (.getBoundingClientRect button)]
                       (js/Math.abs (- (.-clientX event) (* 0.5 (+ (.-left box) (.-right box)))))))]
      (.click (apply min-key distance (array-seq (.querySelectorAll track "button")))))))

(defn- show-playing! [^js button playing?]
  (dom/replace-children! button (if playing? icons/pause icons/play))
  (.setAttribute button "aria-label" (if playing? "Pause history" "Play history"))
  (.setAttribute button "title" (if playing? "Pause (Space)" "Play history (Space)")))

(def panel
  {:id :timeline
   :mount (fn [dispatch]
            {:root (dom/element
                    [:footer.hud-timeline {:aria-label "History"}
                     [:button.icon-button.play-button {:on-click #(dispatch [:toggle-playback])}]
                     [:button.icon-button {:aria-label "Older commit" :title "Older commit (Left arrow)"
                                           :on-click #(dispatch [:step-history -1])}
                      icons/step-back]
                     [:div.timeline-track {:on-click (fn [^js event] (click-nearest! (.-currentTarget event) event))}
                      [:div.timeline-line]
                      [:div.timeline-ticks]
                      [:button.timeline-now {:on-click #(dispatch [:select-snapshot :working-tree])
                                             :title "The files as they are now"} "Now"]]
                     [:button.icon-button {:aria-label "Newer commit" :title "Newer commit (Right arrow)"
                                           :on-click #(dispatch [:step-history 1])}
                      icons/step-forward]
                     [:p.timeline-caption {:aria-live "polite"} ""]])})
   :update (fn [{:keys [root dispatch shown]} {:keys [commits history-status requested-snapshot-id playing?] :as state}]
             (dom/toggle-class! root "is-hidden" (not= :ready history-status))
             (dom/toggle-class! root "is-reading" (shown-pages/awaiting-snapshot? state))
             (dom/on-change! shown :commits commits
                             #(dom/replace-children! (dom/find-in root ".timeline-ticks") (commit-ticks dispatch commits)))
             (dom/on-change! shown :playing? playing?
                             #(show-playing! (dom/find-in root ".play-button") playing?))
             (dom/on-change! shown :current [commits requested-snapshot-id]
                             (fn []
                               (doseq [^js tick (array-seq (.querySelectorAll root ".timeline-tick"))]
                                 (dom/toggle-class! tick "is-current" (= requested-snapshot-id (.getAttribute tick "data-sha"))))
                               (dom/toggle-class! (dom/find-in root ".timeline-now") "is-current"
                                                  (= :working-tree requested-snapshot-id))
                               (dom/set-text! (dom/find-in root ".timeline-caption")
                                              (words/snapshot-caption (assoc state :snapshot {:id requested-snapshot-id}))))))})
