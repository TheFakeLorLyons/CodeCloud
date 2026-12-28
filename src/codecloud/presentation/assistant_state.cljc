(ns codecloud.presentation.assistant-state
  "The assistant pane's state, and the places an answer names."
  (:require [clojure.string :as string]
            [codecloud.agents.presence :as agent-presence]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged]]))

(def initial {:open? false :entries [] :running? false :model nil :ready? false :hub? false})

(defn- ask
  "With no model chosen, opens the model picker. Does nothing while a
  question runs."
  [state text]
  (let [question (string/trim (str text))
        {:keys [running? ready?]} (:assistant state)]
    (cond
      (or (string/blank? question) running?) (unchanged state)
      (not ready?) (changed state (send-effect :view/assistant-model {}))
      :else (changed (assoc-in state [:assistant :running?] true)
                     (send-effect :view/assistant-ask {:text question})))))

(defn- take-message [state {:keys [entries running? model ready? hub?]}]
  (update state :assistant assoc
          :entries (vec entries)
          :running? (boolean running?)
          :model model
          :ready? (boolean ready?)
          :hub? (boolean hub?)))

(def handlers
  {:assistant-ask ask
   :assistant-stop (fn [state] (changed state (send-effect :view/assistant-stop {})))
   :assistant-new (fn [state]
                    (changed (update state :assistant assoc :entries [] :running? false)
                             (send-effect :view/assistant-new {})))
   :assistant-model (fn [state] (changed state (send-effect :view/assistant-model {})))})

(def message-handlers {:host/assistant (quietly take-message)})

;; Places an answer names

(def ^:private reference-parts
  "A path, then a line and an end line, both optional."
  #"^(?:\./)?(.+?)(?::(\d+)(?:[-–](\d+))?)?$")

(defn place-finder
  "(fn [reference]) giving {:path :line} for src/core.clj:12 or a bare
  path, nil when it matches none or several of `paths`."
  [paths]
  (let [known (set paths)
        by-file-name (group-by agent-presence/file-name paths)]
    (fn [reference]
      (when-let [[_ path line] (re-matches reference-parts (str reference))]
        (let [candidates (filter #(or (string/ends-with? % (str "/" path)) (string/ends-with? path (str "/" %)))
                                 (get by-file-name (agent-presence/file-name path)))
              found (cond
                      (contains? known path) path
                      (= 1 (count candidates)) (first candidates))]
          (when found
            {:path found
             :line (some-> line parse-long)}))))))
