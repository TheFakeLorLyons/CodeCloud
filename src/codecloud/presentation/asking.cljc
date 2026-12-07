(ns codecloud.presentation.asking
  "Questions the view asks its host by intent. Each waits under its id until
  the answer finishes the event it named. The view asks only the intents the
  host listed."
  (:require [codecloud.presentation.handling :refer [send-effect]]))

(defn offers? [state intent]
  (contains? (:host-intents state) intent))

(defn asked
  "[state effect] putting a question about `intent` with `arguments` to the
  host, its answer to be appended to event `then`, or [state nil] when the
  host does not answer `intent`."
  [state intent arguments then]
  (if (offers? state intent)
    (let [id (:next-question-id state 1)]
      [(-> state
           (assoc :next-question-id (inc id))
           (assoc-in [:questions id] then))
       (send-effect :view/ask {:id id :intent intent :arguments arguments})])
    [state nil]))

(defn answered
  "[state event] for the host's answer to question `id`: the state no
  longer waiting on it, and the event it named, finished with `value`, or
  nil when nothing waits on `id`."
  [state {:keys [id value]}]
  (if-let [then (get-in state [:questions id])]
    [(update state :questions dissoc id) (conj then value)]
    [state nil]))
