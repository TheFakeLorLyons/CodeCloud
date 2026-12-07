(ns codecloud.render.hud.find-bar
  "The find bar: the query and its switches, the match count, previous and
  next, and the replace row. Keys typed in the bar stay in it; Escape closes
  it, and chords the bar does not answer reach VS Code."
  (:require [clojure.string :as string]
            [codecloud.counting :as counting]
            [codecloud.presentation.find-state :as find-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]
            [codecloud.render.typing :as typing]))

(defn- option-button
  "A switch beside the query, `face` its label."
  [dispatch option face words keys-text]
  [:button.find-option {:type "button" :data-option (name option) :aria-pressed "false"
                        :title (str words " (" (typing/shortcut keys-text) ")") :aria-label words
                        :on-click #(dispatch [:toggle-find-option option])}
   face])

(defn- bar-content [dispatch]
  (let [mac? (typing/mac?)]
    (list
     [:button.icon-button.find-expand {:type "button" :aria-label "Show the replace field" :title "Toggle replace"
                                       :aria-expanded "false" :on-click #(dispatch [:toggle-find-replace])}
      icons/disclosure]
     [:div.find-rows
      [:div.find-row
       [:div.find-field
        [:input.find-query {:type "text" :placeholder "Find" :aria-label "Find" :spellcheck "false" :autocomplete "off"
                            :on-input #(dispatch [:set-find-query (.. % -target -value)])}]
        (option-button dispatch :case? "Aa" "Match case" (if mac? "Ctrl+Alt+C" "Alt+C"))
        (option-button dispatch :word? [:span.find-word-face "ab"] "Match whole word" (if mac? "Ctrl+Alt+W" "Alt+W"))
        (option-button dispatch :regex? [:span.find-regex-face ".*"] "Use regular expression" (if mac? "Ctrl+Alt+R" "Alt+R"))]
       [:span.find-count {:aria-live "polite"} ""]
       [:button.icon-button.find-previous {:type "button" :aria-label "Previous match" :title "Previous match (Shift+Enter)"
                                           :on-click #(dispatch [:find-step :previous])}
        icons/arrow-up]
       [:button.icon-button.find-next {:type "button" :aria-label "Next match" :title "Next match (Enter)"
                                       :on-click #(dispatch [:find-step :next])}
        icons/arrow-down]
       [:button.icon-button.find-close {:type "button" :aria-label "Close" :title "Close (Escape)"
                                        :on-click #(dispatch [:close-find])}
        icons/close]]
      [:div.find-row.find-replace-row
       [:div.find-field
        [:input.find-replacement {:type "text" :placeholder "Replace" :aria-label "Replace" :spellcheck "false"
                                  :autocomplete "off" :on-input #(dispatch [:set-find-replacement (.. % -target -value)])}]]
       [:button.icon-button.find-replace-one {:type "button" :aria-label "Replace" :title "Replace (Enter)"
                                              :on-click #(dispatch [:replace-match])}
        icons/replace-one]
       [:button.icon-button.find-replace-all {:type "button" :aria-label "Replace all"
                                              :title (str "Replace all (" (typing/shortcut "Ctrl+Alt+Enter") ")")
                                              :on-click #(dispatch [:replace-all])}
        icons/replace-all]]])))

(defn- key-action
  "The event a key pressed in the bar asks for, or nil for keys that type
  or that buttons answer themselves."
  [^js event]
  (let [mac? (typing/mac?)
        command? (if mac? (.-metaKey event) (.-ctrlKey event))
        ;; The switches' keys: Alt with the letter, or on macOS, where
        ;; Option types letters of its own, Cmd and Option with it.
        switch? (if mac? (and (.-metaKey event) (.-altKey event)) (and (.-altKey event) (not (.-ctrlKey event))))
        classes (.. event -target -classList)
        in-query? (.contains classes "find-query")
        in-replacement? (.contains classes "find-replacement")
        key-name (.-key event)
        typed (string/lower-case key-name)
        plain-command? (and command? (not (.-altKey event)))
        step (if (.-shiftKey event) :previous :next)]
    (cond
      (and (= "Enter" key-name) command? (.-altKey event)) [:replace-all]
      (and (= "Enter" key-name) in-replacement?) [:replace-match]
      (and (= "Enter" key-name) in-query?) [:find-step step]
      (= "F3" key-name) [:find-step step]
      (and mac? plain-command? (= "g" typed)) [:find-step step]
      (= "Escape" key-name) [:close-find]
      (and switch? (= "KeyC" (.-code event))) [:toggle-find-option :case?]
      (and switch? (= "KeyW" (.-code event))) [:toggle-find-option :word?]
      (and switch? (= "KeyR" (.-code event))) [:toggle-find-option :regex?]
      (and plain-command? (= "f" typed)) [:open-find {:replace? false}]
      (and (not mac?) plain-command? (= "h" typed)) [:open-find {:replace? true}]
      (and mac? command? (.-altKey event) (= "KeyF" (.-code event))) [:open-find {:replace? true}]
      (and plain-command? (not (.-shiftKey event)) (= "s" typed)) [:save-file])))

(defn- on-key!
  "Answers the bar's own keys and keeps every other key typed in the bar
  from the cloud and VS Code, except chords with Ctrl, or Cmd on macOS,
  which go on to VS Code's keybindings, such as the command palette's."
  [dispatch ^js event]
  (let [action (key-action event)
        chord? (if (typing/mac?) (.-metaKey event) (.-ctrlKey event))]
    (when (or action (not chord?))
      (.stopPropagation event))
    (when action
      (.preventDefault event)
      (dispatch action))))

(defn- count-text
  "How many matches there are and which is current, as an editor's find
  says it."
  [find-session matches current]
  (cond
    (find-state/invalid? find-session) "Not a regular expression"
    (string/blank? (:query find-session)) ""
    (empty? matches) "No results"
    current (str (counting/grouped-digits (inc current)) " of " (counting/grouped-digits (count matches)))
    :else (counting/counted (count matches) "match" "matches")))

(defn- show-value!
  "Sets an input's value only when it differs, so its caret stays put while
  it is typed in."
  [^js input value]
  (when (not= value (.-value input))
    (set! (.-value input) value)))

(defn update-bar!
  "Shows or hides the bar, and brings its fields, switches, and count in
  line with the find and the file being edited."
  [{:keys [^js root found-cache]} {:keys [editing buffers] find-session :find}]
  (let [buffer (get buffers (:path editing))
        open? (boolean (and (:open? find-session) buffer))]
    (dom/toggle-class! root "is-open" open?)
    (when open?
      (let [matches (find-state/remembered-matches found-cache buffer find-session)
            current (find-state/current-index matches buffer)
            none? (empty? matches)]
        (show-value! (dom/find-in root ".find-query") (:query find-session))
        (show-value! (dom/find-in root ".find-replacement") (:replacement find-session))
        (doseq [^js button (array-seq (.querySelectorAll root ".find-option"))]
          (let [on? (true? (get find-session (keyword (.getAttribute button "data-option"))))]
            (dom/toggle-class! button "is-on" on?)
            (.setAttribute button "aria-pressed" (str on?))))
        (dom/toggle-class! root "has-replace" (:replace? find-session))
        (.setAttribute (dom/find-in root ".find-expand") "aria-expanded" (str (true? (:replace? find-session))))
        (dom/set-text! (dom/find-in root ".find-count") (count-text find-session matches current))
        (dom/toggle-class! root "finds-nothing" (and none? (not (string/blank? (:query find-session)))))
        (doseq [selector [".find-previous" ".find-next" ".find-replace-one" ".find-replace-all"]]
          (set! (.-disabled (dom/find-in root selector)) none?))))))

(defn focus!
  "Gives the keyboard to the bar's query field, or its replace field for
  `target` :replacement, with the field's text selected."
  [{:keys [^js root]} target]
  (when-let [^js input (dom/find-in root (if (= :replacement target) ".find-replacement" ".find-query"))]
    (.focus input #js {:preventScroll true})
    (.select input)))

(def panel
  {:id :find
   :mount (fn [dispatch]
            (let [root (dom/element (into [:div.hud-find {:role "search" :aria-label "Find in the file"}] (bar-content dispatch)))]
              (.addEventListener root "keydown" #(on-key! dispatch %))
              {:root root :found-cache (atom nil)}))
   :update update-bar!})
