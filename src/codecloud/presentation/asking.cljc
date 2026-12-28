(ns codecloud.presentation.asking
  "Questions the view asks its host. Each waits under an id until the
  answer finishes the event it named."
  (:require [codecloud.presentation.handling :refer [send-effect]]))

(defn offers? [state intent]
  (contains? (:host-intents state) intent))

(defn asked
  "[state effect]. The answer is appended to event `then`. The effect is
  nil when the host doesn't answer `intent`."
  [state intent arguments then]
  (if (offers? state intent)
    (let [id (:next-question-id state 1)]
      [(-> state
           (assoc :next-question-id (inc id))
           (assoc-in [:questions id] then))
       (send-effect :view/ask {:id id :intent intent :arguments arguments})])
    [state nil]))

(defn answered
  "[state event], the event nil when nothing waits on `id`."
  [state {:keys [id value]}]
  (if-let [then (get-in state [:questions id])]
    [(update state :questions dissoc id) (conj then value)]
    [state nil]))
