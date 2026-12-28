(ns codecloud.presentation.slide-view
  "The view of the cloud that a tour's card asks for with :view."
  (:require [codecloud.presentation.choices :as choices]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]))

(defn- names [parts]
  (into #{} (map name) parts))

(defn- model-shown [{:keys [windows]} {:keys [model show light]}]
  (let [window (some #(when (and (windows-state/model? %) (= model (:source %))) %) windows)]
    (cond
      (nil? window) {:note (str model " isn't among the models of this cloud. The cloud file lists them under :models.")}
      (:hidden? window) {:note (str model " is hidden in the cloud.")}
      :else {:window-id (:id window) :show (if (seq show) (names (concat show light)) #{}) :light (names light)})))

(defn- page-shown [{:keys [snapshot visible-ids]} path]
  (let [namespace-id (when snapshot (file-texts/namespace-for-path snapshot path))]
    (cond
      (nil? namespace-id) {:note (str path " isn't in the cloud.")}
      (not (contains? visible-ids namespace-id)) {:note (str path " is hidden in the cloud.")}
      :else {:page-ids (into #{namespace-id} (filter visible-ids) (scene/neighbor-ids snapshot namespace-id)) :lit-id namespace-id})))

(defn- folder-shown [{:keys [snapshot visible-ids]} path]
  (let [page-ids (into #{} (filter visible-ids) (when snapshot (visibility/pages-under snapshot path)))]
    (if (seq page-ids)
      {:page-ids page-ids}
      {:note (str "The cloud shows nothing in " path ".")})))

(defn wanted
  "What the slide at hand shows of the cloud, or nil: the model with
  :window-id and its parts to :show and to :light by name, or :page-ids and
  the :lit-id among them. A :note says why it can't."
  [state]
  (when-let [{:keys [model file folder] :as view} (:view (choices/card state))]
    (cond
      model (model-shown state view)
      file (page-shown state file)
      :else (folder-shown state folder))))

(defn as-seen
  "The state as the cloud on the slide shows what is `wanted`: a page set
  apart with those it is tied to, and nothing else in hand."
  ([state] (as-seen state (wanted state)))
  ([state now-wanted]
   (cond-> state
     now-wanted (assoc :focused-id (:lit-id now-wanted)
                       :hovered-id nil :lifted-folder nil :chosen-part nil :search nil))))
