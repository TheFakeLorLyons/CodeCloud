(ns codecloud.presentation.layer-coloring
  "The colors the cloud's pages and folders take from the color layers
  turned on."
  (:require [codecloud.presentation.layers :as layers]))

(defn enabled-layers
  "Keys of the color layers turned on, as the viewer chose them, or the
  snapshot's defaults while :color-layers is nil."
  [{:keys [color-layers snapshot layer-registry]}]
  (let [offered (set (map :key layer-registry))]
    (into #{} (filter offered) (or color-layers (layers/default-keys snapshot)))))

(defn colored-by-default? [{:keys [active-layers default-layers]}]
  (= active-layers default-layers))

(defn recolored
  "The state with every page's color blended again, preparing each layer
  for the shown pages first when `prepare?`. The default layers follow the
  whole snapshot, so hiding pages never switches layers on or off."
  [{:keys [snapshot visible-snapshot layer-registry color-overrides] :as state} prepare?]
  (let [enabled (enabled-layers state)
        colored (assoc state :active-layers enabled :default-layers (set (layers/default-keys snapshot)))]
    (if visible-snapshot
      (let [contexts (if prepare?
                       (layers/prepare layer-registry visible-snapshot color-overrides)
                       (:layer-contexts state))]
        (assoc colored
               :layer-contexts contexts
               :page-colors (layers/page-colors layer-registry contexts enabled visible-snapshot)
               :folder-hues (layers/folder-hues contexts visible-snapshot)))
      colored)))
