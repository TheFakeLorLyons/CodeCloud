(ns codecloud.render.hud.repl-view
  "The REPL pane: tabs of REPLs and shells over the sky, with tools for the
  shown tab and a body for its session. The header moves the pane and its
  edges resize it, both remembered."
  (:require [clojure.string :as string]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]))

;; Moving and resizing the pane

(def ^:private smallest-width 260)

(def ^:private smallest-height 150)

(defn- pin-to-corner!
  "Anchors the pane by its top left corner where it now is, so dragging
  and resizing move the edges they hold."
  [^js root]
  (let [style (.-style root)]
    (when (string/blank? (.-top style))
      (set! (.-top style) (str (.-offsetTop root) "px"))
      (set! (.-left style) (str (.-offsetLeft root) "px"))
      (set! (.-bottom style) "auto"))))

(defn- current-geometry [^js root]
  {:left (.-offsetLeft root) :top (.-offsetTop root) :width (.-offsetWidth root) :height (.-offsetHeight root)})

(defn- place!
  "Sets the pane's place and size, kept within the window."
  [^js root {:keys [left top width height]}]
  (let [style (.-style root)
        window-width js/window.innerWidth
        window-height js/window.innerHeight
        fitted-width (max smallest-width (min width window-width))
        fitted-height (max smallest-height (min height window-height))]
    (set! (.-width style) (str fitted-width "px"))
    (set! (.-height style) (str fitted-height "px"))
    (set! (.-left style) (str (max 0 (min left (- window-width fitted-width))) "px"))
    (set! (.-top style) (str (max 0 (min top (- window-height fitted-height))) "px"))
    (set! (.-bottom style) "auto")))

(defn- keep-in-window!
  "Moves a pane pinned by its corner back inside a window that changed
  size, as when VS Code's panel opens below the cloud, returning it to the
  place the person chose once there is room again."
  [^js root placed]
  (when-not (string/blank? (.. root -style -top))
    (place! root (or @placed (current-geometry root)))))

(defn- start-drag!
  "Moves the pane with the pointer pressed on its header, keeping the
  header in view, and remembers where it lands."
  [dispatch ^js root ^js event]
  (when (and (zero? (.-button event)) (not (.closest (.-target event) "button")))
    (pin-to-corner! root)
    (let [header-margin 40
          start-left (.-offsetLeft root)
          start-top (.-offsetTop root)]
      (dom/follow-drag! event
                        (fn [dx dy]
                          (set! (.. root -style -left)
                                (str (max (- header-margin (.-offsetWidth root))
                                          (min (+ start-left dx) (- js/window.innerWidth header-margin)))
                                     "px"))
                          (set! (.. root -style -top)
                                (str (max 0 (min (+ start-top dy) (- js/window.innerHeight header-margin))) "px")))
                        #(dispatch [:save-repl-geometry (current-geometry root)])))))

(defn- start-resize!
  "Resizes the pane from the edges `edges` names, a set of :n, :s, :e,
  and :w, within the window, and remembers the size it ends at."
  [dispatch ^js root edges ^js event]
  (when (zero? (.-button event))
    (.stopPropagation event)
    (pin-to-corner! root)
    (let [{:keys [left top width height]} (current-geometry root)
          right (+ left width)
          bottom (+ top height)]
      (dom/follow-drag! event
                        (fn [dx dy]
                          (let [new-left (if (contains? edges :w) (max 0 (min (+ left dx) (- right smallest-width))) left)
                                new-top (if (contains? edges :n) (max 0 (min (+ top dy) (- bottom smallest-height))) top)
                                new-right (if (contains? edges :e) (min js/window.innerWidth (max (+ right dx) (+ new-left smallest-width))) right)
                                new-bottom (if (contains? edges :s) (min js/window.innerHeight (max (+ bottom dy) (+ new-top smallest-height))) bottom)]
                            (place! root {:left new-left :top new-top :width (- new-right new-left) :height (- new-bottom new-top)})))
                        #(dispatch [:save-repl-geometry (current-geometry root)])))))

(def ^:private resize-edges
  {"n" #{:n} "s" #{:s} "e" #{:e} "w" #{:w} "ne" #{:n :e} "nw" #{:n :w} "se" #{:s :e} "sw" #{:s :w}})

;; Tabs

(defn- tabs-summary [{:keys [tabs active sessions]} pinned]
  [active pinned (mapv (fn [tab] (let [tab-session (get sessions tab)]
                                   [tab (:kind tab-session) (:status tab-session) (repl-state/tab-label tab-session)
                                    (repl-state/tab-title tab-session)]))
                       tabs)])

(defn- draw-tabs!
  "Rebuilds the tab strip, each tab with a status light and a close button,
  marks tabs whose session stands in the grid, and scrolls the active tab
  into view."
  [dispatch ^js strip {:keys [tabs active sessions]} pinned]
  (dom/replace-children!
   strip
   (for [tab tabs
         :let [{:keys [kind status] :as tab-session} (get sessions tab)
               label (repl-state/tab-label tab-session)
               in-grid? (contains? pinned tab)]]
     [:div {:class ["repl-tab" (str "is-" (name kind)) (str "is-" (name (or status :idle))) (when (= tab active) "is-active")
                    (when in-grid? "is-pinned")]
            :role "tab"
            :aria-selected (str (= tab active))
            :title (str (repl-state/tab-title tab-session) (when in-grid? ", in the grid"))}
      [:button.repl-tab-select {:on-click #(dispatch [:repl-select-tab tab])}
       [:span.repl-light {:aria-hidden "true"}]
       [:span.repl-tab-label label]
       (when in-grid? [:span.repl-tab-grid icons/grid])]
      [:button.repl-tab-close {:title "Close this tab" :aria-label (str "Close " label)
                               :on-click #(dispatch [:repl-close-tab tab])}
       "×"]]))
  (some-> (dom/find-in strip ".repl-tab.is-active")
          (.scrollIntoView #js {:block "nearest" :inline "nearest"})))

(defn- scroll-tabs! [^js strip ^js event]
  (when (and (zero? (.-deltaX event)) (> (.-scrollWidth strip) (.-clientWidth strip)))
    (.preventDefault event)
    (set! (.-scrollLeft strip) (+ (.-scrollLeft strip) (.-deltaY event)))))

(defn- draw-menu!
  "Fills the menu of new tabs with a REPL, Calva's REPL when Calva is
  there, a shell, Claude Code in a shell, and each terminal VS Code has
  open."
  [dispatch ^js menu terminals calva?]
  (dom/replace-children!
   menu
   (list
    [:button.repl-menu-item {:on-click #(dispatch [:repl-new-tab :repl])} "REPL"]
    (when calva?
      [:button.repl-menu-item {:on-click #(dispatch [:repl-new-tab :calva])} "Calva's REPL"])
    [:button.repl-menu-item {:on-click #(dispatch [:repl-new-tab :shell])} "Shell"]
    [:button.repl-menu-item {:on-click #(dispatch [:start-agent])} "Claude Code"]
    (when (seq terminals)
      (list [:div.repl-menu-heading "VS Code terminals"]
            (for [{terminal-name :name :keys [id]} terminals]
              [:button.repl-menu-item {:on-click #(dispatch [:repl-new-tab :shell id])} terminal-name]))))))

;; The panel

(def panel
  {:id :repl
   :mount (fn [dispatch]
            (let [root (dom/element
                        [:section.hud-repl {:aria-label "REPL and shells"}
                         [:header.repl-header
                          [:div.repl-tabs {:role "tablist"}]
                          [:button.repl-add {:title "Open a REPL, a shell, or Claude Code" :aria-label "Open a REPL, a shell, or Claude Code"
                                             :on-click #(dispatch [:repl-menu])}
                           icons/plus]
                          [:span.repl-spacer]
                          [:button.text-button.repl-connect {:on-click #(dispatch [:repl-connect])} "Connect"]
                          [:button.icon-button.repl-tool.repl-load
                           {:title "Load/Evaluate current file and its requires/dependencies"
                            :aria-label "Load/Evaluate current file and its requires/dependencies"
                            :on-click #(dispatch [:repl-load-following])}
                           icons/load-requires]
                          [:button.icon-button.repl-tool.repl-disconnect
                           {:title "Disconnect" :aria-label "Disconnect" :on-click #(dispatch [:repl-disconnect])}
                           icons/disconnect]
                          [:button.icon-button.repl-tool.repl-interrupt
                           {:title "Interrupt (Ctrl+C)" :aria-label "Interrupt" :on-click #(dispatch [:repl-interrupt])}
                           icons/interrupt]
                          [:button.icon-button.repl-tool {:title "Clear" :aria-label "Clear the log"
                                                          :on-click #(dispatch [:repl-clear])}
                           icons/clear-log]
                          [:button.icon-button.repl-tool.repl-pin {:title "Pin to the grid" :aria-label "Pin this tab to the grid"}
                           icons/grid]
                          [:button.icon-button.repl-tool {:title "Close (R)" :aria-label "Close the pane"
                                                          :on-click #(dispatch [:toggle-repl])}
                           icons/close]]
                         [:div.repl-menu {:role "menu"}]
                         [:div.repl-body]
                         [:div.repl-elsewhere
                          [:p "The grid shows this tab."]
                          [:button.action-button.repl-bring-back "Bring it back here"]]
                         [:p.repl-empty "Open a REPL, a shell, or Claude Code with +."]
                         (for [[edge-name _edges] resize-edges]
                           [:div {:class ["repl-resize" (str "is-" edge-name)] :aria-hidden "true"
                                  :data-edge edge-name}])])
                  ^js header (dom/find-in root ".repl-header")
                  placed (atom nil)
                  shown-tab (atom nil)]
              (.addEventListener root "pointerdown" #(pin-to-corner! root) #js {:capture true})
              (.addEventListener header "pointerdown" #(start-drag! dispatch root %))
              (doseq [^js handle (array-seq (.querySelectorAll root ".repl-resize"))]
                (.addEventListener handle "pointerdown"
                                   #(start-resize! dispatch root (get resize-edges (.. handle -dataset -edge)) %)))
              (.addEventListener js/window "resize" #(keep-in-window! root placed))
              (.addEventListener (dom/find-in root ".repl-pin") "click"
                                 #(when-let [tab @shown-tab] (dispatch [:pin-session tab])))
              (.addEventListener (dom/find-in root ".repl-bring-back") "click"
                                 #(when-let [tab @shown-tab] (dispatch [:unpin {:kind :repl :id tab}])))
              (let [^js strip (dom/find-in root ".repl-tabs")]
                (.addEventListener strip "wheel" #(scroll-tabs! strip %) #js {:passive false}))
              {:root root
               :dispatch dispatch
               :shown-tab shown-tab
               :drawn-tabs (atom nil)
               :drawn-menu (atom nil)
               :placed placed}))
   :update (fn [{:keys [^js root dispatch shown-tab drawn-tabs drawn-menu placed]}
                {:keys [repl] :as state}]
             (let [{:keys [open? active geometry menu-open? terminals calva? following]} repl
                   {:keys [kind status pending terminal?] :as tab-session} (repl-state/active-session state)
                   pinned (into #{} (keep (fn [{:keys [kind id]}] (when (= :repl kind) id)))
                                (mapcat :tabs (get-in state [:grid :cells])))
                   elsewhere? (contains? (windows-state/shown-session-ids state) active)]
               (reset! shown-tab active)
               (dom/toggle-class! root "is-open" open?)
               (dom/toggle-class! root "has-tabs" (some? tab-session))
               (dom/toggle-class! root "is-elsewhere" elsewhere?)
               (doseq [shown-status [:connecting :connected :failed]]
                 (dom/toggle-class! root (str "is-" (name shown-status)) (and (= :repl kind) (= shown-status status))))
               (when (and geometry (not= geometry @placed))
                 (reset! placed geometry)
                 (place! root geometry))
               (when open?
                 (let [summary (tabs-summary repl pinned)]
                   (when (not= summary @drawn-tabs)
                     (reset! drawn-tabs summary)
                     (draw-tabs! dispatch (dom/find-in root ".repl-tabs") repl pinned)))
                 (dom/toggle-class! (dom/find-in root ".repl-menu") "is-open" menu-open?)
                 (when (and menu-open? (not= [terminals calva?] @drawn-menu))
                   (reset! drawn-menu [terminals calva?])
                   (draw-menu! dispatch (dom/find-in root ".repl-menu") terminals calva?)))
               (dom/toggle-class! (dom/find-in root ".repl-connect") "is-hidden"
                                  (or (not= :repl kind) (contains? #{:connected :connecting} status)))
               (dom/toggle-class! (dom/find-in root ".repl-disconnect") "is-hidden"
                                  (or (not= :repl kind) (not (contains? #{:connected :connecting} status))))
               (dom/toggle-class! (dom/find-in root ".repl-load") "is-hidden" (or (not= :repl kind) (nil? following)))
               (dom/toggle-class! (dom/find-in root ".repl-pin") "is-hidden" (or (nil? tab-session) elsewhere?))
               (set! (.-disabled (dom/find-in root ".repl-interrupt"))
                     (not (or (and (= :repl kind) (seq pending)) (and (= :shell kind) (or terminal? (= :running status))))))))})
