(ns codecloud.presentation.display-settings
  "How the cloud shows itself: its sky, code colors, and previews."
  (:require [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.handling :refer [changed quietly remember remembered remembered-toggle]]))

(defn- in-simple-color
  "Without a color, Simple uses the editor theme's."
  [state color-text]
  (assoc state :sky-mode :simple :simple-color (environments/chosen-color color-text)))

(defn- choose-simple-color [state color-text]
  (let [chosen (in-simple-color state color-text)]
    (changed chosen (remember :simple-color (:simple-color chosen)) (remember :sky-mode :simple))))

(defn shown-code-colors [{:keys [settings editor-colors]}]
  (if (and (:editor-colors? settings) editor-colors)
    editor-colors
    code-colors/own))

(defn shown-environment [{:keys [sky-mode spaces simple-color]}]
  (environments/with-simple-color (environments/environment-of sky-mode spaces) simple-color))

(defn definition-preview? [state]
  (not (false? (get-in state [:settings :definition-preview?]))))

(def handlers
  {:cycle-sky-mode (remembered :sky-mode [:sky-mode] #(environments/next-id (:sky-mode %) (:spaces %)))
   :choose-sky-mode (remembered :sky-mode [:sky-mode] (fn [state id] (:id (environments/environment-of id (:spaces state)))))
   :preview-simple-color (quietly in-simple-color)
   :choose-simple-color choose-simple-color
   :toggle-display-mode (remembered :display-mode [:display-mode] #(if (= :names (:display-mode %)) :code :names))
   :toggle-editor-colors (remembered-toggle :editor-colors? [:settings :editor-colors?])
   :toggle-definition-preview (remembered :definition-preview? [:settings :definition-preview?]
                                          #(not (definition-preview? %)))
   :toggle-toolbar-colors (remembered :toolbar-colors [:settings :toolbar-colors]
                                      #(if (= :plain (get-in % [:settings :toolbar-colors])) :colored :plain))
   :toggle-legend (quietly #(update % :legend-open? not))})
