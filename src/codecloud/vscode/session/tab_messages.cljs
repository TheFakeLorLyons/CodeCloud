(ns codecloud.vscode.session.tab-messages
  "Sends VS Code's editor tabs to the view, and opens a tab's file in VS
  Code when the cloud cannot show it."
  (:require [codecloud.io.files :as files]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.window-messages :as window-messages]
            ["path" :as path]))

(defn send-tabs!
  "Sends the view the files VS Code's tabs show, each with the window that
  shows it when one can."
  [{:keys [root-directory] :as session}]
  (common/post! session
                (protocol/message :host/tabs
                                  {:tabs (vec (for [{tab-path :path :as tab} (editors/editor-tabs)
                                                    :let [window (window-messages/file-window session tab-path)]]
                                                (cond-> (assoc tab :path (files/relative-path root-directory tab-path))
                                                  window (assoc :window window))))})))

(defn follow-tabs!
  "Sends the tabs again as they change. Returns a disposable."
  [session]
  (let [settle-milliseconds 300]
    (editors/on-tabs-change! #(common/debounce! session :tabs settle-milliseconds (fn [] (send-tabs! session))))))

(defmethod common/handle-message :view/reveal-tab [{:keys [root-directory]} {tab-path :path}]
  (panels/open-with-default-editor! (path/resolve root-directory tab-path)))
