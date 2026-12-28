(ns codecloud.presentation.ignored-state
  "The Views pane's list of what the cloud leaves out. The host lists a
  folder when it opens."
  (:require [codecloud.model.ignored :as ignored]
            [codecloud.presentation.handling :refer [changed send-effect unchanged]]))

(defn- listing-request [folder]
  (send-effect :view/list-ignored {:path folder}))

(defn- toggle-ignored-open [{:keys [ignored-open? open-ignored-folders] :as state}]
  (if ignored-open?
    (changed (assoc state :ignored-open? false))
    (apply changed (assoc state :ignored-open? true)
           (map listing-request (cons "" (sort open-ignored-folders))))))

(defn- toggle-ignored-folder-open [state folder]
  (if (contains? (:open-ignored-folders state) folder)
    (changed (update state :open-ignored-folders disj folder))
    (changed (update state :open-ignored-folders conj folder) (listing-request folder))))

(defn- toggle-ignored-shown [state path]
  (let [shown (ignored/toggled (:shown-ignored state) path)]
    (changed (assoc state :shown-ignored shown)
             (send-effect :view/save-preference {:key :shown-ignored :value shown}))))

(defn- take-listing [state {:keys [path entries more]}]
  (unchanged (assoc-in state [:ignored-listing path] {:entries (vec entries) :more (or more 0)})))

(def handlers
  {:toggle-ignored-open toggle-ignored-open
   :toggle-ignored-folder-open toggle-ignored-folder-open
   :toggle-ignored-shown toggle-ignored-shown})

(def message-handlers {:host/ignored take-listing})
