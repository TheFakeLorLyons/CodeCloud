(ns codecloud.render.hud.toolbar
  "The buttons at the top."
  (:require [clojure.string :as string]
            [codecloud.presentation.arranging :as arranging]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]))

(def ^:private environment-icons
  {:simple icons/simple
   :auto icons/follow-theme
   :day icons/sun
   :twilight icons/twilight
   :night icons/moon
   :clock icons/clock
   :backrooms icons/backrooms
   :night-library icons/library})

(defn- environment-icon [id]
  (get environment-icons id icons/space))

(defn- environment-choice [dispatch {:keys [id description] environment-name :name} chosen?]
  [:button.sky-choice {:type "button" :role "menuitemradio" :aria-checked (str chosen?) :title description
                       :class (when chosen? "is-chosen")
                       :on-click (fn [^js event]
                                   ;; After a click the menu closes as the pointer
                                   ;; leaves it. After a key it keeps the focus.
                                   (when (pos? (.-detail event))
                                     (.blur (.-currentTarget event)))
                                   (dispatch [:choose-sky-mode id]))}
   (environment-icon id)
   [:span.sky-choice-name environment-name]
   [:span.sky-choice-mark (when chosen? icons/check)]])

(defn- show-environments! [root dispatch {:keys [sky-mode spaces] :as state}]
  (let [chosen (display-settings/shown-environment state)
        label (str "Environment: " (:name chosen) ". Click for the next one")
        ^js button (dom/find-in root ".sky-button")
        choices (fn [environments] (map #(environment-choice dispatch % (= sky-mode (:id %))) environments))]
    (dom/replace-children! button (environment-icon (:id chosen)))
    (.setAttribute button "aria-label" label)
    (dom/replace-children! (dom/find-in root ".sky-menu-list")
                           (concat (choices environments/built-in)
                                   (when (seq spaces)
                                     (cons [:div.sky-menu-heading "Spaces from settings"] (choices spaces)))))))

(defn- simple-color-row [dispatch]
  (let [picked (fn [^js event] (.. event -target -value))]
    [:div.sky-color-row
     [:label.sky-color-name {:for "codecloud-simple-color"} "Simple's color"]
     [:input#codecloud-simple-color.sky-color {:type "color"
                                                :on-input #(dispatch [:preview-simple-color (picked %)])
                                                :on-change #(dispatch [:choose-simple-color (picked %)])}]
     [:button.text-button.sky-color-default {:type "button" :on-click #(dispatch [:choose-simple-color nil])}
      "Default"]]))

(defn- show-simple-color!
  "The editor theme's color when none is chosen."
  [^js root {:keys [simple-color theme-kind]}]
  (let [^js picker (dom/find-in root ".sky-color")
        shown (or simple-color (palette/hex-of (if (= :light theme-kind) :day :night) :sky-zenith))]
    (when (not= shown (.-value picker))
      (set! (.-value picker) shown))
    (dom/toggle-class! (dom/find-in root ".sky-color-default") "is-hidden" (nil? simple-color))))

(defn- set-icon-color! [^js element color-hex]
  (if color-hex
    (.setProperty (.-style element) "--icon-color" color-hex)
    (.removeProperty (.-style element) "--icon-color")))

(defn- show-icon-colors!
  "`toolbar-colors` is :plain, nil, or a map of icon names to colors,
  \"all\" standing for the rest."
  [^js root toolbar-colors]
  (let [chosen (if (map? toolbar-colors) toolbar-colors {})]
    (dom/toggle-class! root "is-colored" (not= :plain toolbar-colors))
    (set-icon-color! root (get chosen "all"))
    (doseq [^js button (array-seq (.querySelectorAll root "[data-icon]"))]
      (set-icon-color! button (get chosen (.getAttribute button "data-icon"))))))

(defn- agents-title
  "`connected` is counted as the Coworkers pane counts."
  [{:keys [serving? problem]} connected]
  (cond
    problem (str "Coworkers. The agent hub did not start: " problem)
    (not serving?) "Coworkers. The agent hub is off"
    (empty? connected) "Coworkers. No agent is connected"
    :else (str "Coworkers: " (string/join ", " (map :name connected)) " connected")))

(defn- windows-menu [dispatch]
  [:div.windows-menu {:role "menu" :aria-label "Windows"}
   [:form.windows-address-form {:on-submit (fn [^js event]
                                             (.preventDefault event)
                                             (let [^js input (.querySelector (.-currentTarget event) "input")]
                                               (dispatch [:open-window {:kind :web :source (.-value input)}])
                                               (set! (.-value input) "")))}
    [:label {:for "codecloud-window-address"} "Show a web page"]
    [:div.windows-address-row
     [:input#codecloud-window-address {:type "text" :placeholder "localhost:3000" :autocomplete "off" :spellcheck "false"
                                       :title "A port alone, such as 3000, shows that port on this computer"}]
     [:button.action-button.is-primary {:type "submit"} "Show"]]]
   [:button.windows-menu-item {:type "button" :on-click #(dispatch [:pick-window-file])}
    icons/document [:span "Show a file from this folder…"]]
   [:div.windows-menu-list]
   [:div.windows-menu-tabs]])

(defn- show-window-list! [^js root dispatch windows]
  (dom/replace-children! (dom/find-in root ".windows-menu-list")
                         (when (seq windows)
                           (cons [:p.windows-menu-heading "Open windows"]
                                 (for [{:keys [id hidden?] :as window} windows]
                                   [:div.windows-menu-entry
                                    [:button.windows-menu-item {:type "button"
                                                                :class (when hidden? "is-off")
                                                                :title (when hidden? "Hidden from the cloud; a click shows it")
                                                                :on-click #(dispatch [:fly-to-window id])}
                                     [:span (windows-state/window-title window)]]
                                    [:button.windows-menu-close {:type "button" :title "Close" :aria-label "Close"
                                                                 :on-click #(dispatch [:close-window id])}
                                     icons/close]])))))

(defn- show-editor-tabs!
  "Each opens as its page, in a window, or in VS Code."
  [^js root dispatch tabs]
  (dom/replace-children! (dom/find-in root ".windows-menu-tabs")
                         (when (seq tabs)
                           (cons [:p.windows-menu-heading "VS Code tabs"]
                                 (for [{:keys [label path active?] :as tab} tabs]
                                   [:button.windows-menu-item {:type "button" :title path
                                                               :class (when active? "is-active")
                                                               :data-path path
                                                               :on-click #(dispatch [:show-editor-tab tab])}
                                    [:span label]])))))

(def panel
  {:id :toolbar
   :mount (fn [dispatch]
            {:root (dom/element
                    [:nav.hud-toolbar {:aria-label "Cloud controls"}
                     [:button.icon-button.search-button {:title "Find (/)" :aria-label "Find" :data-icon "search"
                                                         :on-click #(dispatch [:open-search])}
                      icons/search]
                     [:button.icon-button.new-file-button {:title "New file" :aria-label "New file" :data-icon "newFile"
                                                           :on-click #(dispatch [:new-file nil])}
                      icons/new-file]
                     [:button.icon-button.views-button {:title "Views" :data-icon "views"
                                                        :aria-label "Views"
                                                        :on-click #(dispatch [:toggle-views-panel])}
                      icons/views]
                     [:button.icon-button.arrange-button {:title "Arrange (A)" :data-icon "arrange"
                                                          :aria-label "Arrange"
                                                          :on-click #(dispatch [:toggle-arrange-panel])}
                      icons/arrange]
                     [:button.icon-button.repl-button {:title "REPL (R)" :data-icon "repl"
                                                       :aria-label "REPL"
                                                       :on-click #(dispatch [:toggle-repl])}
                      icons/repl]
                     [:button.icon-button.agents-button {:data-icon "agents" :on-click #(dispatch [:toggle-coworkers])}
                      icons/agents
                      [:span.agents-count {:aria-hidden "true"}]]
                     [:button.icon-button.assistant-button {:title "Assistant (Q)" :data-icon "assistant"
                                                            :aria-label "Assistant"
                                                            :on-click #(dispatch [:toggle-assistant])}
                      icons/assistant]
                     [:div.windows-picker
                      [:button.icon-button.windows-button {:title "Windows" :aria-label "Windows" :aria-haspopup "menu" :data-icon "windows"
                                                           :on-click #(dispatch [:toggle-windows-menu])}
                       icons/windows]
                      (windows-menu dispatch)]
                     [:button.icon-button.grid-button {:title "Grid (G)" :aria-label "Grid" :data-icon "grid"
                                                       :on-click #(dispatch [:toggle-grid])}
                      icons/grid
                      [:span.grid-count {:aria-hidden "true"}]]
                     [:div.sky-picker
                      [:button.icon-button.sky-button {:aria-haspopup "menu" :data-icon "environment" :on-click #(dispatch [:cycle-sky-mode])}]
                      [:div.sky-menu
                       [:div.sky-menu-panel
                        [:div.sky-menu-list {:role "menu" :aria-label "Environments"}]
                        (simple-color-row dispatch)]]]
                     [:button.icon-button {:title "Show the whole cloud (Home)" :aria-label "Show the whole cloud" :data-icon "wholeCloud"
                                           :on-click #(dispatch [:frame-all])}
                      icons/frame-all]
                     [:button.icon-button.legend-button {:title "Legend (?)" :data-icon "legend"
                                                         :aria-label "Legend"
                                                         :on-click #(dispatch [:toggle-legend])}
                      icons/legend]])})
   :update (fn [{:keys [root dispatch shown]}
                {:keys [sky-mode spaces legend-open? views-open? view-filter arrange-open? repl agents presence assistant
                        windows windows-menu-open? grid editor-tabs]
                 :as state}]
             (dom/on-change! shown :windows windows #(show-window-list! root dispatch windows))
             (dom/on-change! shown :tabs editor-tabs #(show-editor-tabs! root dispatch editor-tabs))
             (let [^js menu (dom/find-in root ".windows-menu")
                   was-open? (.contains (.-classList menu) "is-open")]
               (dom/toggle-class! menu "is-open" windows-menu-open?)
               (when (and windows-menu-open? (not was-open?))
                 (js/setTimeout #(some-> (dom/find-in root "#codecloud-window-address") .focus) 0)))
             (dom/toggle-class! (dom/find-in root ".windows-button") "is-active" (or windows-menu-open? (seq windows)))
             (dom/toggle-class! (dom/find-in root ".grid-button") "is-active" (:shown? grid))
             (dom/set-text! (dom/find-in root ".grid-count") (if (seq (:cells grid)) (str (count (:cells grid))) ""))
             (dom/on-change! shown :environments [sky-mode spaces] #(show-environments! root dispatch state))
             (show-simple-color! root state)
             (let [toolbar-colors (get-in state [:settings :toolbar-colors])]
               (dom/on-change! shown :colors [toolbar-colors] #(show-icon-colors! root toolbar-colors)))
             (set! (.-disabled (dom/find-in root ".new-file-button")) (not= :working-tree (get-in state [:snapshot :id])))
             (dom/toggle-class! (dom/find-in root ".legend-button") "is-active" legend-open?)
             (dom/toggle-class! (dom/find-in root ".repl-button") "is-active" (:open? repl))
             (dom/toggle-class! (dom/find-in root ".assistant-button") "is-active"
                                (or (:open? assistant) (:running? assistant)))
             (let [connected (presence-state/connected-agents presence)
                   button (dom/find-in root ".agents-button")]
               (dom/on-change! shown :agents [agents (mapv :name connected)]
                               (fn []
                                 (let [title (agents-title agents connected)]
                                   (.setAttribute button "title" title)
                                   (.setAttribute button "aria-label" title)
                                   (dom/set-text! (dom/find-in root ".agents-count") (if (seq connected) (count connected) ""))
                                   (dom/toggle-class! button "has-problem" (some? (:problem agents))))))
               (dom/toggle-class! button "is-active" (or (:pane-open? presence) (seq connected))))
             (dom/toggle-class! (dom/find-in root ".views-button") "is-active"
                                (or views-open? (visibility/filtering? view-filter)))
             (dom/toggle-class! (dom/find-in root ".arrange-button") "is-active"
                                (or arrange-open? (not (arranging/arranged-by-default? state)))))})
