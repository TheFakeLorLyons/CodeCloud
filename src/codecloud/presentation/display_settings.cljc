(ns codecloud.presentation.display-settings
  "Settings for how the cloud shows itself, such as its sky, its code
  colors, and definition previews, which the host remembers."
  (:require [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.handling :refer [changed quietly remember remembered remembered-toggle]]))

(defn- in-simple-color
  "Simple, shown in the color `color-text` names, or in the editor theme's
  colors when it names none."
  [state color-text]
  (assoc state :sky-mode :simple :simple-color (environments/chosen-color color-text)))

(defn- choose-simple-color [state color-text]
  (let [chosen (in-simple-color state color-text)]
    (changed chosen (remember :simple-color (:simple-color chosen)) (remember :sky-mode :simple))))

(defn shown-code-colors
  "The code colors pages show, the editor theme's while the switch is on
  and the host could read them, and CodeCloud's own otherwise."
  [{:keys [settings editor-colors]}]
  (if (and (:editor-colors? settings) editor-colors)
    editor-colors
    code-colors/own))

(defn shown-environment [{:keys [sky-mode spaces simple-color]}]
  (environments/with-simple-color (environments/environment-of sky-mode spaces) simple-color))

(defn definition-preview?
  "True unless the viewer turned off the preview of definitions while the
  inspect key is held."
  [state]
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
   :toggle-legend (quietly #(update % :legend-open? not))
   :toggle-inspector (remembered-toggle :inspector-minimized? [:inspector-minimized?])
   :toggle-inspector-hidden (remembered-toggle :inspector-hidden? [:inspector-hidden?])})
