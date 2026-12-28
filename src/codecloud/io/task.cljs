(ns codecloud.io.task
  "Promise helpers.")

(defn error-text [error]
  (or (some-> ^js error .-message) (str error)))

(defn coded-error [message code]
  (js/Object.assign (js/Error. message) #js {:code code}))

(defn resolved [value]
  (js/Promise.resolve value))

(defn rejected [error]
  (js/Promise.reject error))

(defn then
  "`step` can be a keyword too, which a promise given it bare ignores."
  [pending step]
  (.then pending #(step %)))

(defn recover [pending handler]
  (.catch pending #(handler %)))

(defn all [promises]
  (.then (js/Promise.all (into-array promises)) vec))

(defn map-limited
  "Runs `start-task` on every item, at most `limit` at once. Results keep
  the items' order."
  [limit start-task items]
  (let [pending-items (vec items)
        item-count (count pending-items)
        results (atom (vec (repeat item-count nil)))
        next-index (atom 0)]
    (letfn [(work-through-queue []
              (let [index @next-index]
                (if (>= index item-count)
                  (resolved nil)
                  (do (swap! next-index inc)
                      (then (start-task (nth pending-items index))
                            (fn [result]
                              (swap! results assoc index result)
                              (work-through-queue)))))))]
      (then (all (doall (repeatedly (min limit item-count) work-through-queue)))
            (fn [_] @results)))))

(defn pause [milliseconds]
  (js/Promise. (fn [fulfill _reject] (js/setTimeout fulfill milliseconds))))

(defn within
  "Resolves to nil after `milliseconds`."
  [milliseconds pending]
  (js/Promise. (fn [fulfill reject]
                 (let [timer (js/setTimeout #(fulfill nil) milliseconds)]
                   (-> pending
                       (.finally #(js/clearTimeout timer))
                       (.then fulfill reject))))))

(defn next-turn
  "Lets the event loop handle what waits, between steps of long work."
  []
  (js/Promise. (fn [fulfill _reject] (js/setImmediate fulfill))))
