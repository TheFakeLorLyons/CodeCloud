(ns codecloud.vscode.editor-zoom
  "Zooming out of the editor into the cloud. Past a threshold the editor's
  font goes back and the cloud opens on the same line."
  (:require [codecloud.io.task :as task]
            [codecloud.model.workspace :as workspace]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.settings :as settings]))

(defn- set-steps! [host steps]
  (reset! (:zoom-steps host) steps)
  (api/set-context! "codecloud.zoomedOut" (pos? steps)))

(defn- restore-font-zoom! [host]
  (let [steps @(:zoom-steps host)]
    (set-steps! host 0)
    (reduce (fn [chain _] (task/then chain (fn [_] (api/execute-command "editor.action.fontZoomIn"))))
            (task/resolved nil)
            (range steps))))

(defn- arrival-for [{:keys [path cursor-line first-visible-line last-visible-line]} text-scale]
  {:file-path path
   :line (workspace/focus-line cursor-line first-visible-line last-visible-line)
   :text-scale text-scale})

(defn enter-cloud!
  "Offers to create a cloud when there is none."
  [host text-scale]
  (let [editor (editors/active-editor-view)]
    (clouds/after-first-search
     (:index host)
     (fn []
       (if (and editor (:on-disk? editor))
         (let [arrival (arrival-for editor text-scale)]
           (if-let [cloud-file (clouds/cloud-file-for (:index host) (:path editor))]
             (clouds/open-cloud! host cloud-file arrival (:view-column editor))
             (clouds/offer-new-cloud! host (:path editor) arrival (:view-column editor))))
         (clouds/choose-cloud! host nil))))))

(defn- zoom-out-key
  "As this platform writes it."
  []
  (let [platform (.-platform js/process)
        mac? (= "darwin" platform)]
    (cond
      (settings/standard-zoom-keys?) (if mac? "Cmd+-" "Ctrl+-")
      mac? "Cmd+Alt+-"
      (= "linux" platform) "Ctrl+Shift+Alt+-"
      :else "Ctrl+Alt+-")))

(defn hint-way-back! []
  (let [hint-milliseconds 6000]
    (prompts/status-message! (str "$(cloud) " (zoom-out-key) " zooms back out to the cloud") hint-milliseconds)))

(defn- percent [share]
  (str (js/Math.round (* 100 share)) "%"))

(defn zoom-out!
  "Steps count at the press, so a held key never outruns them."
  [host]
  (let [steps @(:zoom-steps host)
        threshold (settings/zoom-out-threshold)
        {:keys [action text-scale]} (zoom/zoom-out-press steps threshold)
        message-milliseconds 2500]
    (if (and (= :shrink action) (editors/active-editor-view))
      (do (set-steps! host (inc steps))
          (task/then (api/execute-command "editor.action.fontZoomOut")
                     (fn [_]
                       (prompts/status-message! (str "$(zoom-out) Code at " (percent text-scale) ", cloud at "
                                                     (percent (zoom/arrival-text-scale threshold)))
                                                message-milliseconds))))
      (task/then (restore-font-zoom! host)
                 (fn [_] (enter-cloud! host text-scale))))))

(defn zoom-in!
  "Zooms the window when CodeCloud has no step to undo."
  [host]
  (let [steps @(:zoom-steps host)]
    (if (pos? steps)
      (do (set-steps! host (dec steps))
          (api/execute-command "editor.action.fontZoomIn"))
      (api/execute-command "workbench.action.zoomIn"))))
