(ns codecloud.render.hud.hover
  "The editor's hover for the name under the pointer."
  (:require [codecloud.render.dom :as dom]
            [codecloud.render.hud.pointer :as pointer]
            [codecloud.render.safe-html :as safe-html]))

(defn- show-hover! [^js root {:keys [html x y]}]
  (let [^js body (dom/element [:div.editor-hover-body])]
    (doseq [node (safe-html/nodes html identity)]
      (.appendChild body node))
    (dom/replace-children! root body)
    (.add (.-classList root) "is-shown")
    (pointer/place-beside-pointer! root [x y] [(.-offsetWidth root) (.-offsetHeight root)])))

(def panel
  {:id :editor-hover
   :mount (fn [_dispatch]
            {:root (dom/element [:div.hud-editor-hover {:role "tooltip"}])})
   :update (fn [{:keys [^js root shown]} {hover :editor-hover}]
             (dom/on-change! shown :hover hover
                             #(if (:html hover)
                                (show-hover! root hover)
                                (.remove (.-classList root) "is-shown"))))})
