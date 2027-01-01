(ns codecloud.render.hud.card-talk
  "Talking on a tour's card: what was said so far, under the card's words,
  who hears it, and the box to type in."
  (:require [codecloud.model.tour :as tour]
            [codecloud.presentation.markdown :as markdown]
            [codecloud.presentation.tour-agent :as tour-agent]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.code-text :as code-text]
            [codecloud.render.hud.compose :as compose]
            [codecloud.render.hud.coworkers :as coworkers]
            [codecloud.render.icons :as icons]))

(defn box [dispatch]
  [:div.talk
   [:div.talk-elsewhere {:role "status"}]
   [:div.talk-who {:aria-live "off"}]
   (compose/box {:label "Message" :placeholder "Say something about this card" :send-title "Send (Enter)"
                 :send! (fn [text]
                          (dispatch [:say-on-card text (js/Date.now)])
                          true)})])

;; Who hears it

(defn- show-listener! [^js root dispatch {:keys [agent words ask connect? shell]}]
  (dom/replace-children! (dom/find-in root ".talk-who")
                         (list (when agent (coworkers/initials-mark agent (dom/theme-key) true))
                               [:span.talk-standing words]
                               (when ask
                                 [:button.action-button {:type "button" :on-click #(dispatch [:ask-on-tour (js/Date.now)])} ask])
                               (when connect? (coworkers/connect-button dispatch (:id agent)))
                               (when shell
                                 [:button.action-button.talk-shell {:type "button" :title "Show or hide the shell it runs in"
                                                                    :on-click #(dispatch [:toggle-shell-on-tour shell])}
                                  icons/repl "Shell"]))))

(defn- show-unread! [^js root dispatch {:keys [cards unread]}]
  (let [slides (keep-indexed (fn [index {:keys [title]}] (when (contains? unread title) [(inc index) title])) cards)]
    (dom/replace-children! (dom/find-in root ".talk-elsewhere")
                           (for [[slide title] slides]
                             [:button.talk-answer {:type "button" :on-click #(dispatch [:go-to-slide slide])}
                              "New answer on “" title "”"]))))

(defn- refresh-listener! [^js root dispatch shown state]
  (let [standing (tour-agent/standing state (js/Date.now))]
    (dom/on-change! shown :listener [standing (dom/theme-key)]
                    #(show-listener! root dispatch standing))))

(defn watch-listener!
  "How the agent stands also changes as time goes by."
  [^js root dispatch shown]
  (let [refresh-milliseconds 5000]
    (js/setInterval #(when (and (.contains (.-classList root) "is-open") (:state @shown))
                       (refresh-listener! root dispatch shown (:state @shown)))
                    refresh-milliseconds)))

;; What was said

(defn- show-draft!
  "What was typed and not sent stays with its card."
  [^js root drafts title-before title]
  (when title-before
    (swap! drafts assoc title-before (.-value (compose/input root))))
  (compose/set-text! root (get @drafts title "")))

(defn- show-conversation!
  "The newest comes into view when the end of the card was, or when the
  person has just said it."
  [^js root entries code-colors same-card?]
  (let [at-end? (dom/at-end? (dom/find-in root ".card-text"))
        ^js talk (dom/find-in root ".card-talk")]
    (dom/replace-children! talk (for [{:keys [by text]} entries]
                                  (if (= :person by)
                                    [:p.said-by-person text]
                                    (into [:div.said-by-agent.prose] (markdown/hiccup text {:document? true})))))
    (code-text/color-samples! talk code-colors)
    (when (and same-card? (seq entries) (or at-end? (= :person (:by (peek entries)))))
      (.scrollIntoView (.-lastElementChild talk) #js {:block "nearest"}))))

(defn update! [{:keys [^js root dispatch shown drafts]} {:keys [tour] :as state} {:keys [title]} code-colors]
  (let [title-before (:talk-card @shown)
        entries (tour/conversation (get-in tour [:replies title]) (get-in tour [:answers title :said]))
        card-key [(:path tour) title]]
    (when-not (= card-key title-before)
      (show-draft! root drafts title-before card-key))
    (dom/on-change! shown :talk [card-key entries code-colors]
                    #(show-conversation! root entries code-colors (= card-key title-before)))
    (dom/on-change! shown :unread [(:cards tour) (:unread tour)] #(show-unread! root dispatch tour))
    (refresh-listener! root dispatch shown state)
    (swap! shown assoc :talk-card card-key)))
