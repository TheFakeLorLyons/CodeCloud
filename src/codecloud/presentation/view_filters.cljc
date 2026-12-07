(ns codecloud.presentation.view-filters
  "Named views and the filter, which together decide the pages the cloud
  shows."
  (:require [clojure.string :as string]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged]]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.visibility :as visibility]))

(defn- filtering
  "A handler saving the view filter that `next-filter` makes of the state
  and the event's arguments, framing the cloud again unless `refit?` is
  false."
  ([next-filter] (filtering next-filter true))
  ([next-filter refit?]
   (fn [state & arguments]
     (shown/save-filter state (apply next-filter state arguments) refit?))))

(defn- save-view
  "Asks the host to write the current selection into the cloud file under
  `view-label`."
  [state view-label]
  (let [trimmed (string/trim (or view-label ""))]
    (if (string/blank? trimmed)
      (unchanged state)
      (changed state (send-effect :view/save-view
                                  {:name trimmed
                                   :selection (visibility/as-selection (:named-views state) (:view-filter state)
                                                                       (:snapshot state))})))))

(def handlers
  {:toggle-view (filtering (fn [state view-label] (visibility/toggle-view (:view-filter state) view-label)))
   :show-only (filtering (fn [_state patterns] (visibility/show-only patterns)))
   :hide-page (filtering (fn [state namespace-id] (visibility/hide-pages (:view-filter state) (:snapshot state) [namespace-id])))
   :hide-folder (filtering (fn [state directory] (visibility/hide-folder (:view-filter state) directory)))
   :clear-filter (filtering (fn [_state] visibility/no-filter))
   :toggle-page (filtering (fn [{:keys [view-filter snapshot named-views] :as state} namespace-id]
                             (visibility/toggle-pages view-filter snapshot named-views (shown/visible-ids state) [namespace-id]))
                           false)
   :toggle-folder (filtering (fn [{:keys [view-filter snapshot named-views] :as state} directory]
                               (visibility/toggle-folder view-filter snapshot named-views (shown/visible-ids state) directory))
                             false)
   :toggle-language (filtering (fn [{:keys [view-filter snapshot named-views] :as state} language-id]
                                 (visibility/toggle-language view-filter snapshot named-views (shown/visible-ids state) language-id))
                               false)
   :toggle-folder-open (quietly (fn [state directory]
                                  (update state :open-folders #(if (contains? % directory) (disj % directory) (conj % directory)))))
   :save-view save-view})
