(ns codecloud.render.hud.search
  "The search field and its results."
  (:require [clojure.string :as string]
            [codecloud.counting :as counting]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.search :as search]
            [codecloud.presentation.wording :as wording]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.words :as words]
            [codecloud.render.typing :as typing]))

(defn- result-option [dispatch snapshot selected-index index namespace-id]
  (let [node (get-in snapshot [:namespaces namespace-id])
        selected? (= index selected-index)]
    [:li {:role "option" :aria-selected (str selected?)}
     [:button.search-option {:class (when selected? "is-selected")
                             :tabindex "-1"
                             ;; Keeps the focus in the field, for the arrow
                             ;; keys.
                             :on-mousedown (fn [^js event] (.preventDefault event))
                             :on-click #(dispatch [:search-pick namespace-id])}
      [:span.search-option-name (words/name-heading (scene/label-parts node))]
      [:span.search-option-detail (counting/counted (get-in node [:metrics :lines]) "line" "lines")]]]))

(defn- result-summary [query match-count listed-count]
  (cond
    (string/blank? query) ""
    (zero? match-count) "No matches"
    :else (str (counting/counted match-count "match" "matches")
               (when (> match-count listed-count) (str ", top " listed-count " shown")))))

(defn- on-key-down
  "Keeps the keys it answers from the cloud and VS Code."
  [dispatch ^js event]
  (when-let [event-to-send (when-not (typing/composing-key? event)
                             (case (.-key event)
                               "Enter" [:search-submit]
                               "ArrowDown" [:search-move 1]
                               "ArrowUp" [:search-move -1]
                               "Escape" [:close-search]
                               nil))]
    (.preventDefault event)
    (.stopPropagation event)
    (dispatch event-to-send)))

(defn- show-results! [root ^js input dispatch {:keys [search] snapshot :visible-snapshot :as state}]
  (let [{:keys [query selected]} search
        matches (scene/search-results snapshot query (:visible-ids state))
        listed (take search/search-result-limit matches)
        [singular plural] (wording/unit-words snapshot)
        results (dom/find-in root ".search-results")]
    (.setAttribute input "placeholder" (str "Find a " singular))
    (.setAttribute input "aria-label" (str "Find a " singular))
    (.setAttribute input "aria-expanded" (str (boolean (seq listed))))
    (.setAttribute results "aria-label" (str "Matching " plural))
    (dom/replace-children! results
                           (map-indexed (fn [index namespace-id]
                                          (result-option dispatch snapshot selected index namespace-id))
                                        listed))
    (dom/set-text! (dom/find-in root ".search-summary") (result-summary query (count matches) (count listed)))))

(def panel
  {:id :search
   :mount (fn [dispatch]
            (let [root (dom/element
                        [:div.hud-search {:role "search"}
                         [:input.search-input {:type "search" :placeholder "Find a namespace" :aria-label "Find a namespace"
                                               :spellcheck "false" :autocomplete "off" :role "combobox"
                                               :aria-controls "codecloud-search-results" :aria-expanded "false"}]
                         [:ul#codecloud-search-results.search-results {:role "listbox" :aria-label "Matching namespaces"}]
                         [:p.search-summary {:aria-live "polite"} ""]])
                  ^js input (dom/find-in root ".search-input")]
              (.addEventListener input "input" #(dispatch [:search-query (.-value input)]))
              (.addEventListener input "keydown" #(on-key-down dispatch %))
              {:root root :input input}))
   :update (fn [{:keys [root ^js input dispatch shown]} {:keys [search] snapshot :visible-snapshot :as state}]
             (let [{:keys [open? query selected]} search]
               (dom/toggle-class! root "is-open" open?)
               (dom/on-change! shown :open? open?
                               (fn []
                                 (if open?
                                   (.focus input)
                                   (do (set! (.-value input) "")
                                       (.blur input)))))
               (when open?
                 (dom/on-change! shown :results [query selected snapshot]
                                 #(show-results! root input dispatch state)))))})
