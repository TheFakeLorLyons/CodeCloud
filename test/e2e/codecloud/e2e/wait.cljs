(ns codecloud.e2e.wait
  (:require [promesa.core :as p]))

(defn pause [milliseconds]
  (p/delay milliseconds))

(defn until
  "Resolves to the first truthy value of `test`, or its last value once
  `patience` milliseconds pass. A test that throws counts as falsy."
  ([condition patience] (until condition patience 200))
  ([condition patience interval]
   (let [deadline (+ (js/Date.now) patience)]
     (p/loop []
       (p/let [value (.catch (p/do (condition)) (constantly nil))]
         (if (or value (> (js/Date.now) deadline))
           value
           (p/do (p/delay interval)
                 (p/recur))))))))
