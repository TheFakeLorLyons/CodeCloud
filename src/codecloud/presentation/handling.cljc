(ns codecloud.presentation.handling
  "What the view's handlers return, {:state :effects}, given the whole
  view state and an event's arguments, the effects being what the
  renderer does next, such as [:send message]. Most handlers take one of
  the shapes here, changing only the state or remembering a preference
  with the host."
  (:require [codecloud.protocol :as protocol]))

(defn unchanged
  "The outcome of `state`, changed by the handler or not, with nothing
  more to do."
  [state]
  {:state state :effects []})

(defn changed
  "The outcome of `state` with `effects` to carry out, leaving out nils."
  [state & effects]
  {:state state :effects (vec (remove nil? effects))})

(defn send-effect [message-type fields]
  [:send (protocol/message message-type fields)])

(defn with-notice
  "`state` showing `notice`, among the latest few."
  [state notice]
  (let [kept-notices 4]
    (update state :notices #(vec (take-last kept-notices (conj (vec %) notice))))))

;; Handler shapes, and preferences the host remembers

(defn remember [preference value]
  (send-effect :view/save-preference {:key preference :value value}))

(defn quietly [update-state]
  (fn [state & arguments]
    (unchanged (apply update-state state arguments))))

(defn remembered
  "A handler setting the state at `path` to what `next-value` makes of the
  state and the event's arguments, and remembering it as `preference`."
  [preference path next-value]
  (fn [state & arguments]
    (let [value (apply next-value state arguments)]
      (changed (assoc-in state path value) (remember preference value)))))

(defn remembered-toggle [preference path]
  (remembered preference path #(not (get-in % path))))
