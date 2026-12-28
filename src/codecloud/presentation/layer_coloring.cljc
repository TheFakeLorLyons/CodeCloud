(ns codecloud.presentation.layer-coloring
  "Colors pages and folders by the layers that are on."
  (:require [codecloud.presentation.layers :as layers]
            [codecloud.steps :as steps]))

(defn enabled-layers
  "The viewer's, or the snapshot's defaults while :color-layers is nil."
  [{:keys [color-layers snapshot layer-registry]}]
  (let [offered (set (map :key layer-registry))]
    (into #{} (filter offered) (or color-layers (layers/default-keys snapshot)))))

(defn colored-by-default? [{:keys [active-layers default-layers]}]
  (= active-layers default-layers))

(defn recolored
  "Default layers follow the whole snapshot, so hiding pages never switches
  them. The steps in :coloring don't see the languages VS Code has taught,
  so they go when those may have changed."
  [{:keys [snapshot visible-snapshot layer-registry color-overrides coloring] :as state}]
  (let [enabled (enabled-layers state)
        colored (assoc state :active-layers enabled :default-layers (set (layers/default-keys snapshot)))]
    (if visible-snapshot
      (let [prepared (steps/whole (:prepared coloring) [layers/prepare layer-registry visible-snapshot color-overrides])
            contexts (:result prepared)
            pages (layers/color-pages (:pages coloring) layer-registry contexts enabled visible-snapshot)]
        (assoc colored
               :coloring {:prepared prepared :pages pages}
               :layer-contexts contexts
               :page-colors (steps/results pages)
               :folder-hues (layers/folder-hues contexts visible-snapshot)))
      colored)))
