(ns codecloud.vscode.tours
  "The guide for whoever writes a tour, and the invitation to one that has
  just appeared, as when an agent writes one. Nothing starts by itself."
  (:require [clojure.string :as string]
            [codecloud.agents.roster :as roster]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.panels :as panels]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.session.common :as common]
            ["path" :as path]))

(defn guide-file [{:keys [extension-uri]}]
  (api/uri-path (api/child-uri extension-uri "tours" "README.md")))

(defn- invitation-to
  "By its file's name while the file has a mistake."
  [cloud-file tour-file text]
  (let [tour-path (files/path-within (path/dirname cloud-file) tour-file)
        {:keys [title cards]} (:tour (tour/read-tour text))]
    (cond-> {:path tour-path :title (or title (tour/tour-name tour-path))}
      cards (assoc :slide-count (count cards)))))

(defn- invite!
  "In the cloud when it is in view, else in VS Code."
  [{:keys [presence-summary] :as host} cloud-file tour-file text]
  (let [invitation (invitation-to cloud-file tour-file text)
        maker (some-> (presence-state/tour-maker @presence-summary tour-file) :name roster/agent-words)
        open-session (clouds/session-showing host cloud-file)]
    (if (and open-session (panels/panel-visible? (:panel open-session)))
      (common/post! open-session (protocol/message :host/tour-invitation invitation))
      (task/then (prompts/info-message (string/join (tour/invitation-words maker invitation)) "Start" "Later")
                 (fn [choice]
                   (when (= "Start" choice)
                     (clouds/open-cloud! host cloud-file {:file-path tour-file :tour? true} nil)))))))

(defn- arrived!
  "Several at once come from a checkout, not from someone with a tour to
  give, so those only join the list."
  [{:keys [index tours-made-here] :as host} before after]
  (let [[tour-file & more] (remove (set before) after)
        cloud-file (when tour-file (clouds/cloud-file-for index tour-file))]
    (when (and cloud-file (empty? more) (not (contains? @tours-made-here (clouds/comparison-path tour-file))))
      (task/then (files/read-text tour-file)
                 (fn [text] (when text (invite! host cloud-file tour-file text)))))))

(defn watch-for-new!
  "Once those already there are known. Returns a disposable."
  [{:keys [index] :as host}]
  (clouds/after-first-search index
                             #(add-watch (:tours index) ::invitations (fn [_ _ before after] (arrived! host before after))))
  (api/disposable #(remove-watch (:tours index) ::invitations)))
