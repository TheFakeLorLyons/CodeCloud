(ns codecloud.presentation.handling
  "What an event handler returns: {:state :effects}. Effects are data for
  the renderer, such as [:send message]."
  (:require [codecloud.protocol :as protocol]))

(defn unchanged [state]
  {:state state :effects []})

(defn changed [state & effects]
  {:state state :effects (vec (remove nil? effects))})

(defn send-effect [message-type fields]
  [:send (protocol/message message-type fields)])

(defn with-notice [state notice]
  (let [kept-notices 4]
    (update state :notices #(vec (take-last kept-notices (conj (vec %) notice))))))

;; Handler shapes, and preferences the host remembers

(defn remember [preference value]
  (send-effect :view/save-preference {:key preference :value value}))

(defn quietly [update-state]
  (fn [state & arguments]
    (unchanged (apply update-state state arguments))))

(defn remembered
  "A handler that sets `path` to (next-value state & arguments), and has
  the host remember it."
  [preference path next-value]
  (fn [state & arguments]
    (let [value (apply next-value state arguments)]
      (changed (assoc-in state path value) (remember preference value)))))

(defn remembered-toggle [preference path]
  (remembered preference path #(not (get-in % path))))
