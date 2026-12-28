(ns codecloud.presentation.layer-coloring
  "Colors pages and folders by the layers that are on."
  (:require [codecloud.presentation.layers :as layers]))

(defn enabled-layers
  "The viewer's, or the snapshot's defaults while :color-layers is nil."
  [{:keys [color-layers snapshot layer-registry]}]
  (let [offered (set (map :key layer-registry))]
    (into #{} (filter offered) (or color-layers (layers/default-keys snapshot)))))

(defn colored-by-default? [{:keys [active-layers default-layers]}]
  (= active-layers default-layers))

(defn recolored
  "`prepare?` when the shown pages changed. Default layers follow the whole
  snapshot, so hiding pages never switches them."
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
