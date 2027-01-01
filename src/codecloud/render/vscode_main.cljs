(ns codecloud.render.vscode-main
  "Entry point of the view in a VS Code webview."
  (:require [cljs.reader :as reader]
            [codecloud.protocol :as protocol]
            [codecloud.render.app :as app]))

(defn- saved-view-state
  "The camera, from before VS Code hid the webview."
  [^js api]
  (try
    (when-let [saved (.getState api)]
      (let [view-state (reader/read-string saved)]
        (when (map? view-state) view-state)))
    (catch :default _error nil)))

(defn- vscode-transport []
  (let [^js api (js/acquireVsCodeApi)
        send! (fn [message] (.postMessage api (protocol/encode message)))]
    {:send! send!
     :subscribe! (fn [handler]
                   (.addEventListener js/window "message"
                                      (fn [^js event]
                                        ;; A page in a window of the cloud can send messages
                                        ;; too. Only VS Code's frame shares the cloud's origin.
                                        (when-let [message (when (= js/window.origin (.-origin event))
                                                             (protocol/decode (.-data event)))]
                                          (if (= :host/catch-up (:type message))
                                            (send! (protocol/message :view/caught-up {}))
                                            (handler message))))))
     :view-state (saved-view-state api)
     :save-view-state! (fn [view-state] (.setState api (pr-str view-state)))}))

(defn init! []
  (app/start! (js/document.getElementById "codecloud") (vscode-transport) identity))

(init!)
