(ns codecloud.vscode.session.tab-messages
  "VS Code's editor tabs, for the view."
  (:require [codecloud.io.files :as files]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.window-messages :as window-messages]
            ["path" :as path]))

(defn send-tabs!
  "Each with the kind of window that can show it."
  [{:keys [root-directory] :as session}]
  (common/post! session
                (protocol/message :host/tabs
                                  {:tabs (vec (for [{tab-path :path :as tab} (editors/editor-tabs)
                                                    :let [window (window-messages/file-window session tab-path)]]
                                                (cond-> (assoc tab :path (files/relative-path root-directory tab-path))
                                                  window (assoc :window window))))})))

(defn follow-tabs! [session]
  (let [settle-milliseconds 300]
    (editors/on-tabs-change! #(common/debounce! session :tabs settle-milliseconds (fn [] (send-tabs! session))))))

(defmethod common/handle-message :view/reveal-tab [{:keys [root-directory]} {tab-path :path}]
  (panels/open-with-default-editor! (path/resolve root-directory tab-path)))
