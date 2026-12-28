(ns codecloud.presentation.assistant-state
  "The model of one's own that can give tours: which one is chosen, whether
  it is at work, and what it said last."
  (:require [codecloud.presentation.handling :refer [changed quietly send-effect]]))

(def initial {:model nil :running? false :said nil})

(defn- take-message
  "Whoever chooses another model from the list means to ask it."
  [state message]
  (let [{:keys [model] :as told} (merge initial (select-keys message (keys initial)))
        chosen? (and model (get-in state [:tours :choosing-model?]) (not= model (get-in state [:assistant :model])))]
    (cond-> (assoc state :assistant told)
      chosen? (update :tours assoc :chosen-agent :model :choosing-model? false))))

(def handlers
  {:assistant-stop (fn [state] (changed state (send-effect :view/assistant-stop {})))
   :assistant-model (fn [state] (changed (assoc-in state [:tours :choosing-model?] true) (send-effect :view/assistant-model {})))})

(def message-handlers {:host/assistant (quietly take-message)})
