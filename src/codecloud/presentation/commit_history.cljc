(ns codecloud.presentation.commit-history
  "Stepping and playing through the repository's commits, one snapshot
  each."
  (:require [codecloud.presentation.handling :refer [quietly unchanged]]
            [codecloud.presentation.shown :as shown]))

(defn- commit-index
  "Position of the requested snapshot among the commits, newest first, or
  nil for the working tree."
  [state]
  (let [requested (:requested-snapshot-id state)]
    (first (keep-indexed (fn [index commit] (when (= requested (:sha commit)) index))
                         (:commits state)))))

(defn- step-target
  "Snapshot id one step newer for a positive `direction`, or older, or nil
  past either end."
  [state direction]
  (let [commits (:commits state)
        index (commit-index state)]
    (cond
      (and (nil? index) (neg? direction)) (:sha (first commits))
      (nil? index) nil
      (pos? direction) (if (zero? index) :working-tree (:sha (nth commits (dec index))))
      :else (:sha (get commits (inc index))))))

(defn- toggle-playback
  "Starts or stops playing the history, from the oldest commit when the
  view shows the working tree."
  [state]
  (cond
    (:playing? state) (unchanged (assoc state :playing? false))
    (empty? (:commits state)) (unchanged state)
    (nil? (commit-index state)) (shown/select-snapshot (assoc state :playing? true) (:sha (peek (:commits state))))
    :else (unchanged (assoc state :playing? true))))

(defn- playback-tick
  "Steps a playing history one commit newer, stopping at the working tree."
  [state]
  (if (and (:playing? state) (not (shown/awaiting-snapshot? state)))
    (let [target (step-target state 1)]
      (if target
        (shown/select-snapshot (cond-> state (= :working-tree target) (assoc :playing? false)) target)
        (unchanged (assoc state :playing? false))))
    (unchanged state)))

(def handlers
  {:select-snapshot (fn [state snapshot-id] (shown/select-snapshot (assoc state :playing? false) snapshot-id))
   :step-history (fn [state direction]
                   (if-let [target (step-target state direction)]
                     (shown/select-snapshot (assoc state :playing? false) target)
                     (unchanged state)))
   :toggle-playback toggle-playback
   :playback-tick playback-tick})

(def message-handlers
  {:host/history (quietly (fn [state {:keys [commits available?]}]
                            (assoc state :commits (vec commits) :history-status (if available? :ready :unavailable))))})
