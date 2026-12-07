(ns codecloud.e2e.check
  "A driver's checks. The runner reads their counts from the file
  CODECLOUD_E2E_RESULT names."
  (:refer-clojure :exclude [run!])
  (:require ["fs" :as fs]
            [promesa.core :as p]))

(defonce ^:private results (atom []))

(defonce ^:private cleanups (atom ()))

(defn check!
  ([label passed?] (check! label passed? nil))
  ([label passed? detail]
   (swap! results conj {:label label :passed? (boolean passed?)})
   (println (str (if passed? "ok   " "FAIL ") label
                 (when (and (not passed?) (some? detail))
                   (str "\n     " (if (string? detail) detail (pr-str detail))))))
   (boolean passed?)))

(defn failed? []
  (boolean (some (complement :passed?) @results)))

(defn on-finish!
  "Runs `cleanup` when the driver ends, the latest registered first."
  [cleanup]
  (swap! cleanups conj cleanup))

(defn- run-cleanups!
  "Runs each cleanup whether or not those before it failed."
  []
  (let [pending @cleanups]
    (reset! cleanups ())
    ;; Native .catch: on nbb, p/catch rethrows an error thrown inside a
    ;; promesa callback when its handler returns nil.
    (reduce (fn [chain cleanup]
              (.catch (p/then chain (fn [_] (cleanup))) (constantly nil)))
            (p/resolved nil)
            pending)))

(defn- report! []
  (let [failed (remove :passed? @results)
        result-file (.. js/process -env -CODECLOUD_E2E_RESULT)]
    (when result-file
      (fs/writeFileSync result-file (pr-str {:checks (count @results) :failed (mapv :label failed)})))
    (println (str (count @results) " checks, " (count failed) " failed"))
    (if (seq failed) 1 0)))

(defn run!
  "Runs a driver's steps and cleanups, exiting nonzero when a check failed
  or a step threw. A driver stopped from outside cleans up too, so the
  editors and displays it started end with it."
  [steps]
  (doseq [signal ["SIGINT" "SIGTERM"]]
    (.once js/process signal
           (fn []
             (check! "the driver runs to its end" false "stopped from outside")
             (p/then (run-cleanups!) (fn [_] (.exit js/process (report!)))))))
  (-> (p/do (steps))
      (p/catch (fn [error]
                 (check! "the driver runs to its end" false (or (.-stack error) (str error)))))
      (p/then (fn [_] (run-cleanups!)))
      (p/then (fn [_] (.exit js/process (report!))))))
