(ns codecloud.io.task
  "Promise helpers that let asynchronous IO read as a pipeline of plain
  functions.")

(defn error-text
  "What went wrong, as an Error's message or else the value as text."
  [error]
  (or (some-> ^js error .-message) (str error)))

(defn coded-error
  "An Error with `message` carrying `code`, as Node's own errors do."
  [message code]
  (js/Object.assign (js/Error. message) #js {:code code}))

(defn resolved [value]
  (js/Promise.resolve value))

(defn rejected [error]
  (js/Promise.reject error))

(defn then
  "Runs `step` on the promise's value; `step` may return a value or a
  promise."
  [pending step]
  (.then pending step))

(defn recover
  "Runs `handler` on the promise's error and continues with its result."
  [pending handler]
  (.catch pending handler))

(defn all
  "Promise of a vector holding the results of every promise, in order."
  [promises]
  (.then (js/Promise.all (into-array promises)) vec))

(defn map-limited
  "Applies `start-task` to every item with at most `limit` in flight,
  resolving to the results in item order."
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

(defn pause
  "Promise that resolves after `milliseconds`, letting other work run."
  [milliseconds]
  (js/Promise. (fn [fulfill _reject] (js/setTimeout fulfill milliseconds))))

(defn next-turn
  "Promise that resolves once the event loop has handled what waits, so a
  long run of work lets other work in between its steps."
  []
  (js/Promise. (fn [fulfill _reject] (js/setImmediate fulfill))))
