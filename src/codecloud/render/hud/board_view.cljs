(ns codecloud.render.hud.board-view
  "What stands on the whiteboard but its code, which the canvas draws: a
  slide's card with its choices, the first slide with all the others, and a
  mistake in the tour's file."
  (:require [codecloud.model.tour :as tour]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.markdown :as markdown]
            [codecloud.presentation.slide-code :as slide-code]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.card-talk :as card-talk]
            [codecloud.render.hud.code-text :as code-text]
            [codecloud.render.icons :as icons]))

(defn- leave-button [dispatch]
  (icons/button "Leave the tour (Esc)" icons/close #(dispatch [:leave-tour]) {:class "board-leave"}))

(defn- share-out! [^js surface code-share]
  (.setProperty (.-style surface) "--code-share" (str code-share "fr"))
  (.setProperty (.-style surface) "--card-share" (str (- 1 code-share) "fr")))

(defn- start-divider-drag!
  "Moves the border between the code and the card."
  [dispatch ^js event]
  (let [^js surface (.closest (.-currentTarget event) ".board-surface")
        ^js code-half (dom/find-in surface ".board-code")
        ^js card-half (dom/find-in surface ".board-card")
        code-width (.-offsetWidth code-half)
        both-widths (+ code-width (.-offsetWidth card-half))
        share-at (fn [dx] (tour-state/board-split (/ (+ code-width dx) both-widths)))
        last-share (atom (share-at 0))]
    (dom/follow-drag! event
                      (fn [dx _dy]
                        (share-out! surface (reset! last-share (share-at dx))))
                      #(dispatch [:resize-board @last-share]))))

;; Choices

(defn- choice-button [dispatch {:keys [label look hint event]} number]
  [:button.choice {:type "button" :class (str "is-" (name look)) :title hint :on-click #(dispatch event)}
   (when number [:kbd.choice-key (str number)])
   label])

(defn- show-choices!
  "The buttons under the card's words, and what was picked."
  [^js root dispatch state card]
  (let [standing (choices/standing state card)]
    (dom/replace-children! (dom/find-in root ".card-choices")
                           (cons (when-not (contains? #{nil :open} standing)
                                   [:span.standing {:data-standing (name standing) :role "status"} (choices/standing-words state card)])
                                 (map #(choice-button dispatch %1 %2) (choices/buttons state) (iterate inc 1))))))

(defn- show-many!
  "Accepting many changes at once, on the first slide."
  [^js root dispatch {:keys [open kinds to-accept to-undo] :as many}]
  (dom/replace-children! (dom/find-in root ".overview-many")
                         (when many
                           (concat
                            [[:span.many-open (if (pos? open) (str open " open") "None open")]]
                            (for [{:keys [kind titles chosen?]} kinds]
                              [:button.many-kind {:type "button" :aria-pressed (str chosen?) :on-click #(dispatch [:choose-cards titles])}
                               (str (if kind (name kind) "All") " " (count titles))])
                            [(when (seq to-accept)
                               (choice-button dispatch {:label (str "Accept " (count to-accept)) :look :accept :hint "Use their new code"
                                                        :event [:pick to-accept :accept]} nil))
                             (when (seq to-undo)
                               (choice-button dispatch {:label (str "Undo " (count to-undo)) :look :undo :hint "Take these back"
                                                        :event [:undo-picks to-undo]} nil))]))))

;; The first slide

(defn- small-slide
  "Its code small, or its first words when it has none."
  [dispatch slide {:keys [title say] :as card} {:keys [code? acceptable?]}]
  [:div.small-slide {:class (when (tour/sketch? card) "is-sketch")}
   [:button.slide-open {:type "button" :data-slide slide :on-click #(dispatch [:go-to-slide slide])}
    (if code?
      [:span.slide-picture {:data-slide slide}]
      (into [:div.slide-words.prose] (markdown/hiccup (or say "") {:document? true})))
    [:span.slide-title [:span.slide-number (str slide)] title [:span.standing] [:span.slide-answer]]]
   (when acceptable?
     [:label.slide-choose {:title "Pick this change, to accept several at once"}
      [:input {:type "checkbox" :aria-label (str "Pick " title) :on-change #(dispatch [:choose-cards [title]])}]])])

(defn- show-standings! [^js root {:keys [tour] :as state}]
  (doseq [[^js element {:keys [title] :as card}] (map vector (array-seq (.querySelectorAll root ".small-slide")) (:cards tour))
          :let [^js standing (dom/find-in element ".standing")
                ^js chooser (dom/find-in element ".slide-choose input")]]
    (set! (.. standing -dataset -standing) (name (or (choices/standing state card) "")))
    (dom/set-text! standing (or (choices/standing-words state card) ""))
    (dom/set-text! (dom/find-in element ".slide-answer") (if (contains? (:unread tour) title) "New answer" ""))
    (when chooser
      (set! (.-checked chooser) (contains? (:chosen tour) title)))))

(defn- problem-lines [dispatch {:keys [path problems cards]}]
  (when (seq problems)
    (list
     [:p (if (seq cards)
           "The tour's file has a mistake, so this is the tour as it was before."
           "This tour can't be read yet.")]
     [:ul (for [{:keys [line message]} problems]
            [:li [:b (str "Line " line ": ")] message])]
     [:button.action-button {:type "button" :on-click #(dispatch [:open-beside path (:line (first problems))])}
      icons/open-file "Open the file"])))

(defn- show-card! [^js root {:keys [title kind say] :as card} code-colors]
  (let [^js words (dom/find-in root ".card-words")]
    (dom/replace-children! words
                           (list (when kind [:p.card-kind {:class (when (tour/sketch? card) "is-sketch")} (name kind)])
                                 [:h2.card-title title]
                                 (into [:div.prose] (markdown/hiccup (or say "") {:document? true}))))
    (code-text/color-samples! words code-colors)
    (set! (.-scrollTop (dom/find-in root ".card-text")) 0)))

(defn- show-tour-number!
  "Hidden while there is no other tour to go to."
  [^js root {:keys [tours] :as state}]
  (let [number (tour-state/tour-number state)
        tour-count (count (:paths tours))]
    (dom/toggle-class! (dom/find-in root ".overview-tours") "is-hidden" (or (< tour-count 2) (zero? number)))
    (dom/set-text! (dom/find-in root ".tour-number") (str "Tour " number " of " tour-count))
    (set! (.-disabled (dom/find-in root ".tour-above")) (<= number 1))
    (set! (.-disabled (dom/find-in root ".tour-below")) (= number tour-count))))

(def panel
  {:id :board
   :mount (fn [dispatch]
            (let [root (dom/element
                        [:div.hud-board
                         [:div.board-surface
                          [:div.board-problem {:role "alert"}]
                          [:div.board-view {:role "group" :title "Drag to turn it, scroll to go nearer, double-click to go back"}
                           [:p.view-note {:role "status"}]
                           [:button.view-in-cloud {:type "button" :title "Go there in the cloud" :aria-label "Go there in the cloud"
                                                   :on-pointerdown (fn [^js event] (.stopPropagation event))
                                                   :on-click #(dispatch [:go-to-view])}
                            icons/cloud]]
                          [:div.board-code [:p.board-note {:role "status"}] [:div.slide-files]]
                          [:button.action-button.aside-back {:type "button" :title "Back to where you looked this up (Esc)"
                                                             :on-click #(dispatch [:step-back])}
                           icons/step-back "Back"]
                          [:div.board-divider {:title "Drag to resize, double-click to even them" :aria-hidden "true"
                                               :on-pointerdown #(start-divider-drag! dispatch %)
                                               :on-dblclick #(dispatch [:resize-board nil])}]
                          [:section.board-card {:aria-live "polite"}
                           (leave-button dispatch)
                           [:div.card-text [:div.card-words] [:div.card-talk]]
                           [:div.card-choices]
                           (card-talk/box dispatch)
                           [:footer.card-footer
                            (icons/button "All the slides (Home)" icons/grid #(dispatch [:go-to-slide 0]) {:class "card-overview"})
                            [:span.card-tour]
                            (icons/button "The slide before (Left)" icons/step-back #(dispatch [:step-slide -1]) {:class "card-back"})
                            [:span.card-number]
                            (icons/button "The next slide (Right)" icons/step-forward #(dispatch [:step-slide 1]) {:class "card-forward"})]]
                          [:section.board-overview
                           [:header.overview-header
                            [:h2.card-title.overview-title]
                            [:div.overview-tours
                             (icons/button "The tour above (Up)" icons/arrow-up #(dispatch [:change-tour -1]) {:class "tour-above"})
                             [:span.tour-number]
                             (icons/button "The tour below (Down)" icons/arrow-down #(dispatch [:change-tour 1]) {:class "tour-below"})]
                            [:button.action-button.is-primary.overview-begin {:type "button" :title "The first slide (Right)"
                                                                              :on-click #(dispatch [:step-slide 1])}
                             "Begin" icons/step-forward]
                            (leave-button dispatch)]
                           [:div.overview-tools
                            [:div.overview-many]
                            [:div.overview-switches
                             [:label.overview-switch.always-listen
                              {:title (str "On every tour from the next one on, its agent waits for what you pick and type. Each time it wakes, its model "
                                           "gets your whole conversation with it again. Off, it listens once you ask it to.")}
                              [:input {:type "checkbox" :on-change #(dispatch [:listen-on-tours (.. ^js % -currentTarget -checked)])}]
                              "Agents always listen"]
                             [:label.overview-switch.agent-writes
                              {:title "What it proposes from now on is made at once, and each change can be undone. Off, it waits until you accept it."}
                              [:input {:type "checkbox" :on-change #(dispatch [:let-agent-write (.. ^js % -currentTarget -checked)])}]
                              "Let the agent write"]]]
                           [:div.overview-slides]]]])
                  shown (atom {})]
              (card-talk/watch-listener! root dispatch shown)
              {:root root :shown shown :drafts (atom {})}))
   :update (fn [{:keys [^js root dispatch shown] :as board} {:keys [tour board-split] :as state}]
             ;; Not for longer than the tour, since it holds every text.
             (swap! shown assoc :state (when tour state))
             (when tour
               (let [{:keys [title cards slide problems]} tour
                     card (choices/card state)
                     code-colors (display-settings/shown-code-colors state)
                     ^js surface (dom/find-in root ".board-surface")
                     view-words (some-> card slide-code/view-words)
                     code? (and card (or (slide-code/has-code? state card) (some? (seq (:asides tour)))))]
                 (dom/on-change! shown :split board-split #(share-out! surface board-split))
                 (dom/toggle-class! surface "is-overview" (nil? card))
                 (dom/toggle-class! surface "has-aside" (some? (seq (:asides tour))))
                 (dom/toggle-class! surface "has-view" (some? view-words))
                 (dom/toggle-class! surface "is-all-view" (and view-words (not code?)))
                 (dom/toggle-class! surface "is-all-text" (and card (not code?) (not view-words)))
                 (dom/on-change! shown :view view-words #(.setAttribute (dom/find-in root ".board-view") "aria-label" (or view-words "")))
                 (dom/on-change! shown :problems [problems (count cards)]
                                 #(dom/replace-children! (dom/find-in root ".board-problem") (problem-lines dispatch tour)))
                 (if card
                   (do (dom/on-change! shown :card [card code-colors] #(show-card! root card code-colors))
                       (dom/on-change! shown :choices [(choices/buttons state) (choices/standing-words state card)]
                                       #(show-choices! root dispatch state card))
                       (card-talk/update! board state card code-colors))
                   (let [{:keys [acceptable] :as many} (choices/many state)
                         looks (mapv (fn [overview-card] {:code? (slide-code/has-code? state overview-card)
                                                          :acceptable? (contains? acceptable (:title overview-card))})
                                     cards)]
                     (dom/on-change! shown :cards [cards looks]
                                     #(dom/replace-children! (dom/find-in root ".overview-slides")
                                                             (map (partial small-slide dispatch) (iterate inc 1) cards looks)))
                     (dom/on-change! shown :many many #(show-many! root dispatch many))
                     (set! (.-checked (dom/find-in root ".agent-writes input")) (boolean (:agent-writes? tour)))
                     (set! (.-checked (dom/find-in root ".always-listen input")) (boolean (get-in state [:agents :listen-on-tours?])))
                     (dom/on-change! shown :standings [cards looks (:answers tour) (:chosen tour) (:unread tour)] #(show-standings! root state))))
                 (dom/toggle-class! (dom/find-in root ".overview-slides") "has-many" (> (count cards) 9))
                 (dom/set-text! (dom/find-in root ".overview-title") title)
                 (dom/set-text! (dom/find-in root ".card-tour") title)
                 (dom/set-text! (dom/find-in root ".card-number") (str slide " / " (count cards)))
                 (show-tour-number! root state)
                 (set! (.-disabled (dom/find-in root ".overview-begin")) (empty? cards))
                 (set! (.-disabled (dom/find-in root ".card-forward")) (= slide (count cards))))))})
