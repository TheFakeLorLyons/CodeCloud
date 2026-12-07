(ns codecloud.vscode.session.ask-messages
  "The view's questions by intent, answered through
  codecloud.vscode.capabilities."
  (:require [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.capabilities :as capabilities]
            [codecloud.vscode.session.common :as common]))

(defmethod common/handle-message :view/ask [{:keys [root-directory host] :as session} {:keys [id intent arguments]}]
  (task/then (capabilities/answer {:root-directory root-directory
                                   :grammar-state (:grammars host)
                                   :log! (:log! host)}
                                  intent
                                  arguments)
             #(common/post! session (protocol/message :host/answer {:id id :value %}))))
