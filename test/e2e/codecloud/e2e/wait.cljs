(ns codecloud.e2e.wait
  (:require [promesa.core :as p]))

(defn pause [milliseconds]
  (p/delay milliseconds))

(defn until
  "Resolves to the first truthy value, or the last after `patience`
  milliseconds. One that throws is falsy."
  ([condition patience] (until condition patience 200))
  ([condition patience interval]
   (let [deadline (+ (js/Date.now) patience)]
     (p/loop []
       (p/let [value (.catch (p/do (condition)) (constantly nil))]
         (if (or value (> (js/Date.now) deadline))
           value
           (p/do (p/delay interval)
                 (p/recur))))))))
