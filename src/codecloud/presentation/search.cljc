(ns codecloud.presentation.search
  "The search, listing the shown pages whose names match the query and
  lifting the one picked."
  (:require [codecloud.presentation.handling :refer [changed quietly unchanged]]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.shown :as shown]))

(def closed
  "The search while it is closed."
  {:open? false :query "" :selected 0})

(def search-result-limit
  "Most namespaces the search lists."
  8)

(defn search-results
  "Ids of the shown pages the search lists, most important first."
  [{:keys [visible-snapshot search] :as state}]
  (vec (take search-result-limit (scene/search-results visible-snapshot (:query search) (shown/visible-ids state)))))

(defn- lift-search-result [state namespace-id]
  (let [[state source-effect] (shown/request-sources (repl-state/follow-page (assoc state
                                                                                    :search closed
                                                                                    :focused-id namespace-id
                                                                                    :menu nil)
                                                                             namespace-id)
                                                     [namespace-id])]
    (changed state source-effect [:lift namespace-id])))

(defn- search-submit [state]
  (let [results (search-results state)]
    (if (seq results)
      (lift-search-result state (get results (get-in state [:search :selected] 0) (first results)))
      (unchanged state))))

(def handlers
  {:open-search (quietly #(assoc-in % [:search :open?] true))
   :close-search (quietly #(assoc % :search closed))
   :search-query (quietly (fn [state query] (assoc state :search {:open? true :query query :selected 0})))
   :search-move (quietly (fn [state direction]
                           (let [result-count (count (search-results state))]
                             (if (pos? result-count)
                               (update-in state [:search :selected] #(mod (+ (or % 0) direction) result-count))
                               state))))
   :search-submit search-submit
   :search-pick lift-search-result})
