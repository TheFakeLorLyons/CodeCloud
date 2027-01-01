(ns codecloud.render.hud.messages
  "Reading progress, a chord waiting for its second key, notices, and the
  empty cloud's message."
  (:require [codecloud.agents.roster :as roster]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]))

(defn- chord-status [first-key]
  {:message (str first-key " pressed. Enter loads/evaluates current file, Shift+Enter loads/evaluates it and its "
                 "requires/dependencies, and Ctrl+Alt+D interrupts the evaluations.")})

(def status-panel
  {:id :status
   :mount (fn [_dispatch]
            {:root (dom/element [:div.hud-status {:role "status"}
                                 [:span.status-message ""]
                                 [:span.status-bar [:span.status-fill]]])})
   :update (fn [{:keys [root]} {:keys [status chord]}]
             (let [shown (or status (some-> chord chord-status))]
               (dom/toggle-class! root "is-open" (some? shown))
               (dom/set-text! (dom/find-in root ".status-message") (or (:message shown) ""))
               (dom/toggle-class! (dom/find-in root ".status-bar") "is-hidden" (nil? status))
               (let [^js fill (dom/find-in root ".status-fill")]
                 (set! (.. fill -style -width) (str (* 100 (or (:progress shown) 0)) "%")))))})

(defn- invitation-notice [dispatch {:keys [path] :as invitation} maker]
  (let [[whose what] (tour/invitation-words maker invitation)]
    [:p.notice.tour-invitation
     [:span [:b whose] what]
     [:button.action-button.is-primary {:type "button" :on-click #(dispatch [:start-tour path])} "Start"]
     [:button.action-button {:type "button" :title "It waits in the Tours pane" :on-click #(dispatch [:put-off-tour])} "Later"]]))

(def notices-panel
  {:id :notices
   :mount (fn [_dispatch]
            {:root (dom/element [:div.hud-notices {:role "status"}])})
   :update (fn [{:keys [root dispatch shown]} {:keys [notices tours presence drawing-lost?]}]
             (let [{:keys [later? path] :as invitation} (:invitation tours)
                   maker (when invitation (some-> (presence-state/tour-maker presence path) :name roster/agent-words))]
               (dom/on-change! shown :notices [notices invitation maker drawing-lost?]
                               #(dom/replace-children!
                                 root
                                 (list
                                  (when drawing-lost?
                                    [:p.notice [:span "The graphics crashed. The cloud comes back by itself, within about two minutes."]])
                                  (when (and invitation (not later?)) (invitation-notice dispatch invitation maker))
                                  (map-indexed (fn [index notice]
                                                 [:p.notice [:span notice]
                                                  (icons/button "Dismiss" icons/close (fn [_] (dispatch [:dismiss-notice index])))])
                                               notices))))))})

(def empty-panel
  {:id :empty
   :mount (fn [dispatch]
            {:root (dom/element
                    [:div.hud-empty
                     [:h2.empty-heading ""]
                     [:p.empty-text ""]
                     [:button.action-button.empty-action {:on-click #(dispatch [:clear-filter])} "Show everything"]])})
   :update (fn [{:keys [root]} {:keys [snapshot visible-ids]}]
             (let [nothing-here? (and snapshot (empty? (:namespaces snapshot)))
                   filtered-away? (and snapshot (not nothing-here?) (empty? visible-ids))]
               (dom/toggle-class! root "is-open" (or nothing-here? filtered-away?))
               (dom/toggle-class! (dom/find-in root ".empty-action") "is-hidden" (not filtered-away?))
               (dom/set-text! (dom/find-in root ".empty-heading")
                              (if filtered-away? "Every page is hidden" "No code here yet"))
               (dom/set-text! (dom/find-in root ".empty-text")
                              (if filtered-away?
                                ""
                                "Add code here, or loosen :include, :ignore, or :languages in the cloud file."))))})
