(ns codecloud.render.hud.toolbar
  "The buttons at the top."
  (:require [clojure.string :as string]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.presence-state :as presence-state]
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

(defn- let-go-after-click!
  "A button clicked with the pointer gives up the focus, which would ring it
  at the next key. Clicked by key it stays where the keyboard is."
  [^js event]
  (when (pos? (.-detail event))
    (.blur (.-currentTarget event))))

(defn- environment-choice [dispatch {:keys [id description] environment-name :name}]
  [:button.sky-choice {:type "button" :role "menuitemradio" :title description :data-environment (name id)
                       :on-click (fn [^js event]
                                   ;; The menu closes as the pointer leaves it.
                                   (let-go-after-click! event)
                                   (dispatch [:choose-sky-mode id]))}
   (environment-icon id)
   [:span.sky-choice-name environment-name]
   [:span.sky-choice-mark icons/check]])

(defn- list-environments! [root dispatch spaces]
  (let [choices (fn [environments] (map #(environment-choice dispatch %) environments))]
    (dom/replace-children! (dom/find-in root ".sky-menu-list")
                           (concat (choices environments/built-in)
                                   (when (seq spaces)
                                     (cons [:div.sky-menu-heading "Spaces from settings"] (choices spaces)))))))

(defn- show-environment!
  "Marks the choice where it stands, since the list closes when what has
  the focus leaves it."
  [^js root {:keys [sky-mode] :as state}]
  (let [chosen (display-settings/shown-environment state)
        ^js button (dom/find-in root ".sky-button")]
    (dom/replace-children! (dom/find-in button ".tool-icon") (environment-icon (:id chosen)))
    (.setAttribute button "aria-label" (str "Environment: " (:name chosen) ". Click for the next one"))
    (doseq [^js choice (array-seq (.querySelectorAll root ".sky-choice"))
            :let [chosen? (= (name sky-mode) (.getAttribute choice "data-environment"))]]
      (dom/toggle-class! choice "is-chosen" chosen?)
      (.setAttribute choice "aria-checked" (str chosen?)))))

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

(defn- agents-label
  "For screen readers. `connected` is counted as the Coworkers pane counts."
  [{:keys [serving? problem]} connected]
  (cond
    problem (str "Coworkers. The agent hub did not start: " problem)
    (not serving?) "Coworkers. The agent hub is off"
    (empty? connected) "Coworkers. No agent is connected"
    :else (str "Coworkers: " (string/join ", " (map :name connected)) " connected")))

(defn- windows-menu [dispatch]
  [:div.windows-menu {:role "menu" :aria-label "Windows"}
   [:form.windows-address-form {:on-keydown (fn [^js event]
                                              (when (= "Escape" (.-key event))
                                                ;; The cloud's keys work again at once.
                                                (.blur ^js (.-target event))
                                                (dispatch [:escape])))
                                :on-submit (fn [^js event]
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

(defn- keep-under-pointer!
  "As one button opens to its name, the one left closes, and those farther
  from the toolbar's fixed end move. Has this one open far enough to stay
  under the pointer, which would end up on the next after a longer name."
  [^js event]
  (let [^js button (.-currentTarget event)
        ^js toolbar (.closest button ".hud-toolbar")
        ^js box (.getBoundingClientRect toolbar)
        [before [_button & after]] (split-with (fn [^js item] (not (.contains item button))) (array-seq (.-children toolbar)))
        [from-end between] (if (.closest toolbar ".is-flipped")
                             [(- (.-clientX event) (.-left box)) before]
                             [(- (.-right box) (.-clientX event)) after])
        closed-width (.-offsetHeight button)
        gap (js/parseFloat (.-columnGap (js/getComputedStyle toolbar)))
        past-pointer 12]
    (.setProperty (.-style button) "--least-width"
                  (str (max closed-width (+ (- from-end (* (count between) (+ closed-width gap))) past-pointer)) "px"))))

(defn- tool
  "A button that opens to its label and key under the pointer. `icon-name` is
  what the toolbar's colors are set by, and a `badge` goes over the corner."
  [icon-name icon [label key-text] {:keys [on-click] :as attributes} & [badge]]
  [:button.icon-button (assoc attributes
                              :type "button" :aria-label label :aria-keyshortcuts key-text :data-icon icon-name
                              :on-pointerenter keep-under-pointer!
                              :on-click (fn [event]
                                          (let-go-after-click! event)
                                          (on-click event)))
   [:span.tool-icon icon]
   [:span.tool-label [:span.tool-name label] (when key-text [:kbd.tool-key key-text])]
   (when badge [badge {:aria-hidden "true"}])])

(def panel
  {:id :toolbar
   :mount (fn [dispatch]
            {:root (dom/element
                    [:nav.hud-toolbar {:aria-label "Cloud controls"}
                     (tool "search" icons/search ["Find" "/"] {:class "search-button" :on-click #(dispatch [:open-search])})
                     (tool "newFile" icons/new-file ["New file" "N"] {:class "new-file-button" :on-click #(dispatch [:new-file nil])})
                     (tool "views" icons/views ["Views" "V"] {:class "views-button" :on-click #(dispatch [:toggle-pane :views])})
                     (tool "arrange" icons/arrange ["Arrange" "A"] {:class "arrange-button" :on-click #(dispatch [:toggle-pane :arrange])})
                     (tool "repl" icons/repl ["REPL" "R"] {:class "repl-button" :on-click #(dispatch [:toggle-repl])})
                     (tool "agents" icons/agents ["Coworkers" "C"] {:class "agents-button" :on-click #(dispatch [:toggle-pane :coworkers])}
                           :span.agents-count)
                     (tool "tours" icons/tours ["Tours" "T"] {:class "tours-button" :on-click #(dispatch [:toggle-pane :tours])}
                           :span.tours-waiting)
                     [:div.windows-picker
                      (tool "windows" icons/windows ["Windows" "W"] {:class "windows-button" :aria-haspopup "menu"
                                                                     :on-click #(dispatch [:toggle-windows-menu])})
                      (windows-menu dispatch)]
                     (tool "grid" icons/grid ["Grid" "G"] {:class "grid-button" :on-click #(dispatch [:toggle-grid])} :span.grid-count)
                     [:div.sky-picker
                      (tool "environment" nil ["Environment" "E"] {:class "sky-button" :aria-haspopup "menu" :on-click #(dispatch [:cycle-sky-mode])})
                      [:div.sky-menu
                       [:div.sky-menu-panel
                        [:div.sky-menu-list {:role "menu" :aria-label "Environments"}]
                        (simple-color-row dispatch)]]]
                     (tool "wholeCloud" icons/frame-all ["Whole cloud" "Home"] {:class "whole-cloud-button" :on-click #(dispatch [:frame-all])})
                     (tool "legend" icons/legend ["Legend" "?"] {:class "legend-button" :on-click #(dispatch [:toggle-legend])})])})
   :update (fn [{:keys [root dispatch shown]}
                {:keys [sky-mode spaces legend-open? repl tours agents presence windows windows-menu-open? grid editor-tabs]
                 :as state}]
             (dom/on-change! shown :windows windows #(show-window-list! root dispatch windows))
             (dom/on-change! shown :tabs editor-tabs #(show-editor-tabs! root dispatch editor-tabs))
             (let [^js menu (dom/find-in root ".windows-menu")
                   was-open? (.contains (.-classList menu) "is-open")]
               (dom/toggle-class! menu "is-open" windows-menu-open?)
               (when (and windows-menu-open? (not was-open?))
                 (js/setTimeout #(some-> (dom/find-in root "#codecloud-window-address") .focus) 0)))
             (dom/set-text! (dom/find-in root ".grid-count") (if (seq (:cells grid)) (str (count (:cells grid))) ""))
             (dom/on-change! shown :spaces [spaces] #(list-environments! root dispatch spaces))
             (dom/on-change! shown :environments [sky-mode spaces] #(show-environment! root state))
             (show-simple-color! root state)
             (let [toolbar-colors (get-in state [:settings :toolbar-colors])]
               (dom/on-change! shown :colors [toolbar-colors] #(show-icon-colors! root toolbar-colors)))
             (set! (.-disabled (dom/find-in root ".new-file-button")) (not= :working-tree (get-in state [:snapshot :id])))
             (dom/set-text! (dom/find-in root ".tours-waiting") (if (:invitation tours) "1" ""))
             (let [connected (presence-state/connected-agents presence)
                   button (dom/find-in root ".agents-button")]
               (dom/on-change! shown :agents [agents (mapv :name connected)]
                               (fn []
                                 (.setAttribute button "aria-label" (agents-label agents connected))
                                 (dom/set-text! (dom/find-in root ".agents-count") (if (seq connected) (count connected) ""))
                                 (dom/toggle-class! button "has-problem" (some? (:problem agents))))))
             ;; Lit only while what it opens is open.
             (doseq [[button-selector open?] {".views-button" (panes/open? state :views)
                                              ".arrange-button" (panes/open? state :arrange)
                                              ".repl-button" (:open? repl)
                                              ".agents-button" (panes/open? state :coworkers)
                                              ".tours-button" (panes/open? state :tours)
                                              ".windows-button" windows-menu-open?
                                              ".grid-button" (:shown? grid)
                                              ".legend-button" legend-open?}]
               (dom/toggle-class! (dom/find-in root button-selector) "is-active" open?)))})
