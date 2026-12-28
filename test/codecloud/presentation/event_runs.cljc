(ns codecloud.presentation.event-runs
  (:require [codecloud.presentation.ui-state :as ui-state]))

(defn handle-all
  "Collects every effect."
  [state events]
  (reduce (fn [{:keys [state effects]} event]
            (let [outcome (ui-state/handle state event)]
              {:state (:state outcome) :effects (into effects (:effects outcome))}))
          {:state state :effects []}
          events))
