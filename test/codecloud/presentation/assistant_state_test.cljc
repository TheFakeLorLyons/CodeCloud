(ns codecloud.presentation.assistant-state-test
  (:require [clojure.test :refer [deftest is]]
            [codecloud.presentation.assistant-state :as assistant-state]
            [codecloud.presentation.event-runs :as event-runs]
            [codecloud.presentation.ui-state :as ui-state]))

(defn- sent [events]
  (keep (fn [[effect-kind message]] (when (= :send effect-kind) message))
        (:effects (event-runs/handle-all ui-state/initial-state events))))

(deftest the-host-tells-how-the-model-stands
  (let [{:keys [state]} (ui-state/handle ui-state/initial-state [:host {:type :host/assistant :model "claude-test" :running? true :said "Done."}])]
    (is (= {:model "claude-test" :running? true :said "Done."} (:assistant state)))
    (is (= assistant-state/initial (:assistant (:state (ui-state/handle state [:host {:type :host/assistant}])))))))

(deftest the-host-is-asked-to-stop-it-or-offer-others
  (is (= [{:type :view/assistant-stop}] (sent [[:assistant-stop]])))
  (is (= [{:type :view/assistant-model}] (sent [[:assistant-model]]))))
