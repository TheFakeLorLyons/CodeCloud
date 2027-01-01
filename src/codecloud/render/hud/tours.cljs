(ns codecloud.render.hud.tours
  "The Tours pane: the tours found, a box to ask an agent for one and whom
  to ask, a tour of what has changed, and a way to write one."
  (:require [codecloud.agents.roster :as roster]
            [codecloud.counting :refer [counted]]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.model.uncommitted :as uncommitted]
            [codecloud.presentation.agent-request :as agent-request]
            [codecloud.presentation.markdown :as markdown]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.compose :as compose]
            [codecloud.render.hud.coworkers :as coworkers]
            [codecloud.render.hud.dock :as dock]
            [codecloud.render.icons :as icons]))

(defn- tour-row [dispatch {:keys [tours] :as state} path]
  [:li.tour-row
   [:button.tour-start {:type "button" :title path :on-click #(dispatch [:start-tour path])}
    icons/tours
    [:span.tour-name (tour/tour-name path)]
    (when (= path (get-in tours [:invitation :path])) [:span.tour-new "New"])
    (when-let [[slide slide-count] (tour-state/left-at state path)] [:span.tour-place (str "Slide " slide " of " slide-count)])
    [:span.tour-folder (source/directory-of path)]]
   (icons/button "Open its file" icons/open-file #(dispatch [:open-beside path 1]) {:aria-label (str "Open " path)})])

;; Asking for one

(defn- ask!
  "With nobody to ask, what was typed stays while one is connected."
  [dispatch shown wish]
  (dispatch [:ask-for-tour wish])
  (some? (:asked @shown)))

(defn- wish-box [dispatch shown]
  (compose/box {:label "What a tour should be about" :placeholder "Ask for one, such as “review how saving works”"
                :send! (partial ask! dispatch shown)
                :beside (icons/button "Copy it for an agent in another terminal" icons/copy
                                      #(compose/submit! (fn [wish]
                                                          (dispatch [:copy-tour-request wish])
                                                          false)
                                                        %)
                                      {:class "needs-text" :disabled true})
                :below [:button.action-button.is-primary.needs-text.ask-agent
                        {:type "button" :disabled true :on-click #(compose/submit! (partial ask! dispatch shown) %)}]}))

(defn- agent-choice [dispatch theme-key asked {agent-name :name :keys [id unconnected?] :as agent}]
  (let [chosen? (= id (:id asked))]
    [:button.agent-choice {:type "button" :role "radio" :aria-checked (str chosen?)
                           :class (when chosen? "is-selected")
                           :data-focus (str "ask:" id)
                           :on-click #(dispatch [:choose-agent id])}
     (coworkers/initials-mark agent theme-key true)
     [:span.agent-choice-name agent-name]
     (when unconnected? [:span.agent-choice-note "not connected"])]))

(defn- whom-to-ask
  "The agents to choose from, how the model stands, and the ways to have
  more to choose from."
  [dispatch agents asked serving? {:keys [model running? said]} theme-key]
  (list
   (if (seq agents)
     [:div.agent-choices {:role "radiogroup" :aria-label "Which agent to ask"}
      (map (partial agent-choice dispatch theme-key asked) agents)]
     [:p.pane-note (if serving? "No agent is connected yet." "The agent hub is off, so no agent can connect.")])
   (when running?
     [:div.model-at-work {:role "status"}
      [:span (str (roster/agent-words model) " is at work")]
      [:button.action-button {:type "button" :data-focus "stop" :on-click #(dispatch [:assistant-stop])} "Stop"]])
   (when said
     (into [:div.model-said.prose] (markdown/hiccup said {})))
   [:div.agent-ways
    [:button.action-button {:type "button" :data-focus "connect" :on-click #(dispatch [:connect-agent])}
     icons/agents "Connect an agent"]
    [:button.action-button {:type "button" :data-focus "model" :title "A model of your own, by an API key or on this computer"
                            :on-click #(dispatch [:assistant-model])}
     icons/assistant (if model "Change the model" "Choose a model")]]))

(defn begin-wish! [{:keys [^js root]} wish]
  (compose/set-text! root wish)
  (.focus (compose/input root) #js {:preventScroll true}))

(def panel
  {:id :tours
   :mount (fn [dispatch]
            (let [shown (atom {})]
              {:root (dom/element
                      [:aside.hud-tours {:aria-label "Tours"}
                       (dock/pane-header dispatch :tours "Tours")
                       [:p.tours-empty.pane-note "A tour is a slideshow of the code, on which you can accept or reject changes and talk "
                        "with the agent that gives it. It is kept in a file whose name ends in .tour.edn."]
                       [:ul.tour-list]
                       (wish-box dispatch shown)
                       [:div.whom-to-ask]
                       [:button.action-button.review-changes {:type "button" :title "A slide for each change since the last commit"
                                                              :on-click #(dispatch [:review-changes nil])}
                        icons/tours [:span.changed-files]]
                       [:button.action-button.new-tour {:type "button" :on-click #(dispatch [:new-tour])}
                        icons/plus "Write one yourself"]])
               :shown shown}))
   :update (fn [{:keys [root dispatch shown]} {:keys [tours working-snapshot assistant] :as state}]
             (when (panes/open? state :tours)
               (let [{:keys [paths invitation places]} tours
                     serving? (get-in state [:agents :serving?])
                     agents (mapv #(assoc (select-keys % [:id :name :initials :hue]) :unconnected? (agent-request/unconnected? %))
                                  (agent-request/agents state))
                     asked (agent-request/at-hand state)]
                 (swap! shown assoc :asked asked)
                 (dom/set-text! (dom/find-in root ".ask-agent") (agent-request/ask-label asked))
                 (dom/toggle-class! (dom/find-in root ".tours-empty") "is-hidden" (seq paths))
                 (dom/on-change! shown :list [paths (:path invitation) places]
                                 #(dom/replace-children! (dom/find-in root ".tour-list")
                                                         (map (partial tour-row dispatch state) paths)))
                 (dom/on-change! shown :whom [agents (:id asked) serving? assistant (dom/theme-key)]
                                 #(dom/rebuild! (dom/find-in root ".whom-to-ask")
                                                (whom-to-ask dispatch agents asked serving? assistant (dom/theme-key))))
                 (dom/on-change! shown :changed (select-keys working-snapshot [:id :time])
                                 #(let [changed-count (count (uncommitted/changed-files working-snapshot))]
                                    (dom/toggle-class! (dom/find-in root ".review-changes") "is-hidden" (zero? changed-count))
                                    (dom/set-text! (dom/find-in root ".changed-files") (str "Review " (counted changed-count "changed file"))))))))})
