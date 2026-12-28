(ns codecloud.presentation.commit-history
  "Stepping and playing through the repository's commits."
  (:require [codecloud.presentation.handling :refer [quietly unchanged]]
            [codecloud.presentation.shown :as shown]))

(defn- commit-index
  "Newest first. nil for the working tree."
  [{:keys [commits]} snapshot-id]
  (first (keep-indexed (fn [index commit] (when (= snapshot-id (:sha commit)) index)) commits)))

(defn- step-from
  "The snapshot a step from `snapshot-id`, or nil past either end."
  [{:keys [commits] :as state} snapshot-id direction]
  (let [index (commit-index state snapshot-id)]
    (cond
      (and (nil? index) (neg? direction)) (:sha (first commits))
      (nil? index) nil
      (pos? direction) (if (zero? index) :working-tree (:sha (nth commits (dec index))))
      :else (:sha (get commits (inc index))))))

(defn- step
  "nil past either end."
  [state direction]
  (when-let [target (step-from state (:requested-snapshot-id state) direction)]
    (shown/select-snapshot (cond-> state (= :working-tree target) (assoc :playing? false))
                           target
                           (step-from state target direction))))

(defn- toggle-playback
  "From the oldest commit when the working tree shows."
  [state]
  (cond
    (:playing? state) (unchanged (assoc state :playing? false))
    (empty? (:commits state)) (unchanged state)
    (nil? (commit-index state (:requested-snapshot-id state)))
    (let [oldest (:sha (peek (:commits state)))]
      (shown/select-snapshot (assoc state :playing? true) oldest (step-from state oldest 1)))
    :else (unchanged (assoc state :playing? true))))

(defn- playback-tick [state]
  (if (and (:playing? state) (not (shown/awaiting-snapshot? state)))
    (or (step state 1) (unchanged (assoc state :playing? false)))
    (unchanged state)))

(defn- take-unread
  "Stays on what shows, or playing would wait forever."
  [{:keys [requested-snapshot-id snapshot] :as state} {:keys [snapshot-id]}]
  (cond-> state
    (= requested-snapshot-id snapshot-id) (assoc :requested-snapshot-id (:id snapshot) :playing? false)))

(def handlers
  {:select-snapshot (fn [state snapshot-id] (shown/select-snapshot (assoc state :playing? false) snapshot-id))
   :step-history (fn [state direction]
                   (or (step (assoc state :playing? false) direction) (unchanged state)))
   :toggle-playback toggle-playback
   :playback-tick playback-tick})

(def message-handlers
  {:host/history (quietly (fn [state {:keys [commits available?]}]
                            (assoc state :commits (vec commits) :history-status (if available? :ready :unavailable))))
   :host/snapshot-unread (quietly take-unread)})
