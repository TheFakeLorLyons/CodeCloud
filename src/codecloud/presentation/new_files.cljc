(ns codecloud.presentation.new-files
  "Making a file from the cloud, then editing it once the host has written it."
  (:require [codecloud.model.source :as source]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.handling :refer [changed send-effect unchanged with-notice]]
            [codecloud.presentation.navigation :as navigation]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.shown :as shown]))

(defn- context-directory
  "Of the file being edited, else of what is lifted, else the cloud's own."
  [state]
  (or (some-> (get-in state [:editing :path]) source/directory-of)
      (some->> (:focused-id state) (get (:namespaces (:snapshot state))) page/directory)
      (:lifted-folder state)
      ""))

(defn- new-file [state directory]
  (if (= :working-tree (get-in state [:snapshot :id]))
    (changed (assoc state :menu nil) (send-effect :view/new-file {:directory (or directory (context-directory state))}))
    (unchanged (with-notice (assoc state :menu nil) "History is read-only. Return to Now to make a file."))))

(defn- advance-pending-edit
  "One step toward editing the new file: its page, then its text, then the
  caret. Gives up on a file whose page never shows."
  [{:keys [state effects] :as outcome}]
  (let [{:keys [path line column requested? waited] :as pending} (:pending-edit state)
        snapshot (:snapshot state)
        namespace-id (when (and pending (= :working-tree (:id snapshot))) (file-texts/namespace-for-path snapshot path))
        most-snapshots-waited 4
        joined (fn [{next-state :state next-effects :effects}] {:state next-state :effects (into effects next-effects)})]
    (cond
      (nil? pending) outcome
      (nil? namespace-id) (cond-> outcome (> waited most-snapshots-waited) (update :state dissoc :pending-edit))

      (some #(= path (:path %)) (file-texts/source-of state namespace-id))
      (let [{shown :state shown-effects :effects}
            (if (contains? (:visible-ids state) namespace-id)
              (let [[settled lift-effects] (shown/set-down-everything (assoc (dissoc state :pending-edit) :menu nil))]
                {:state (assoc settled :focused-id namespace-id) :effects (conj (vec lift-effects) [:lift namespace-id])})
              (navigation/show-place (dissoc state :pending-edit) {:path path :line (inc line)}))
            {begun :state begun-effects :effects} (edit-session/begin-editing shown {:namespace-id namespace-id :path path
                                                                                     :position [line column]})]
        {:state begun :effects (-> effects (into shown-effects) (into begun-effects))})

      requested? outcome
      :else (let [[requested source-effect] (shown/request-sources (assoc-in state [:pending-edit :requested?] true) [namespace-id])]
              (joined (changed requested source-effect))))))

(defn- take-created [state {:keys [path line column]}]
  (advance-pending-edit (unchanged (assoc state :pending-edit {:path path :line (or line 0) :column (or column 0) :waited 0}))))

(defn carrying-pending-edit
  "`take-message`, then a step toward editing a new file. `snapshot?`
  counts the snapshots it waits through."
  [take-message snapshot?]
  (fn [state message]
    (advance-pending-edit (take-message (cond-> state
                                          (and snapshot? (:pending-edit state)) (update-in [:pending-edit :waited] inc))
                                        message))))

(def handlers {:new-file new-file})

(def message-handlers {:host/created take-created})
