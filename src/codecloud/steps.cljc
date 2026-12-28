(ns codecloud.steps
  "Work done after every edit, of which an edit changes little. A step is
  given itself from last time as `before`, or nil, and keeps what would come
  out the same. A `call` is [function & arguments]. The function must read
  nothing else, or its results go stale.")

(defn whole
  "{:result} of one call."
  [before [work & arguments :as call]]
  (if (= call (:call before))
    before
    {:call call :result (apply work arguments)}))

(defn each
  "The step whose `results` are those of the call for each key, with that
  key's inputs, a vector, as its last arguments."
  [before [work & arguments :as call] inputs-by-key]
  (let [items-before (when (= call (:call before)) (:items before))]
    {:call call
     :items (into {}
                  (map (fn [[item-key inputs]]
                         (let [[inputs-before :as item] (get items-before item-key)]
                           [item-key (if (and item (= inputs-before inputs))
                                       item
                                       [inputs (apply work (concat arguments inputs))])])))
                  inputs-by-key)}))

(defn results
  "{key result} of a step made by `each`."
  [step]
  (update-vals (:items step) peek))
