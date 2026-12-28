(ns codecloud.presentation.switches
  "On/off preferences that follow the viewer from cloud to cloud."
  (:require [codecloud.presentation.handling :refer [remembered-toggle]]))

(def views-sections
  "The sections of the Views pane that close from their headings."
  {:appearance-open? true
   :peeking-open? true
   :saved-views-open? true
   :languages-open? true
   :file-types-open? true
   :window-list-open? true})

(def starting
  "Every switch and how it starts. [:toggle switch] flips one."
  (merge views-sections
         {:totals-open? false
          :title-summary-hidden? false
          :auto-hide-bars? false
          :lines-hidden? false
          :ui-flipped? false
          :tint-clouds? true
          :committed-hides-new? true
          :inspector-minimized? false
          :inspector-hidden? false}))

(defn chosen
  "All the switches, as `preferences` has them where it says."
  [preferences]
  (into starting (filter (comp boolean? val)) (select-keys preferences (keys starting))))

(defn toggle [state switch]
  ((remembered-toggle switch [switch]) state))

(def handlers {:toggle toggle})
