(ns codecloud.render.typing
  "Typing into the cloud, through a hidden text area at the caret."
  (:require [clojure.string :as string]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.shown :as shown]
            [codecloud.render.dom :as dom]))

(defn mac? []
  (string/includes? (or (.-platform js/navigator) "") "Mac"))

(defn inspect-key?
  "Ctrl or Cmd, without Alt."
  [^js event]
  (and (or (.-ctrlKey event) (.-metaKey event)) (not (.-altKey event))))

(defn composing-key?
  "Whether the key goes to an input method, as the Enter that takes the word
  it offers does."
  [^js event]
  (let [;; What browsers report as the key code then, Safari for that Enter too.
        composition-key-code 229]
    (or (.-isComposing event) (= composition-key-code (.-keyCode event)))))

(defn committed-key?
  "The inspect key with Shift."
  [^js event]
  (and (inspect-key? event) (.-shiftKey event)))

(defn uses-key?
  "Whether the field with the keyboard takes this key. A box just checked
  or a slider just dragged leaves the others to the cloud."
  [^js event]
  (let [^js target (.-target event)
        key-name (.-key event)]
    (case (.-tagName target)
      "TEXTAREA" true
      "INPUT" (case (.-type target)
                "checkbox" (= " " key-name)
                "range" (or (= "Home" key-name) (string/starts-with? key-name "Arrow"))
                true)
      false)))

(defn keep-used-keys!
  "Those a pane's own controls use never reach the cloud."
  [^js pane]
  (.addEventListener pane "keydown"
                     (fn [^js event]
                       (when (or (uses-key? event)
                                 (and (= " " (.-key event)) (= "BUTTON" (.. event -target -tagName))))
                         (.stopPropagation event)))))

(defn shortcut
  "Keys written as Ctrl+Alt+R, in macOS's symbols there."
  [keys-text]
  (if (mac?)
    (-> keys-text
        (string/replace "Ctrl+" "⌘")
        (string/replace "Alt+" "⌥")
        (string/replace "Shift+" "⇧"))
    keys-text))

(defn- evaluation-scope
  "By Calva's keys for Enter. nil for Enter and Shift+Enter, which break the line."
  [^js event]
  (let [control? (or (.-ctrlKey event) (.-metaKey event))
        shift? (.-shiftKey event)
        alt? (.-altKey event)]
    (cond
      (and control? alt? shift?) :file-to-caret
      (and control? alt?) :to-caret
      (and control? shift?) :enclosing
      control? :form
      (and alt? shift?) :top-level-to-caret
      alt? :top-level)))

(defn- key-edit
  "An event, or nil for keys left to the browser and VS Code."
  [^js event on-mac?]
  (let [shift? (.-shiftKey event)
        command? (if on-mac? (.-metaKey event) (.-ctrlKey event))
        word? (if on-mac? (.-altKey event) (.-ctrlKey event))
        line-key? (and on-mac? (.-metaKey event))
        typed-key (string/lower-case (.-key event))]
    (case (.-key event)
      "ArrowLeft" [:edit :move (cond line-key? :line-start word? :word-left :else :left) shift?]
      "ArrowRight" [:edit :move (cond line-key? :line-end word? :word-right :else :right) shift?]
      "ArrowUp" [:edit :move (if line-key? :file-start :up) shift?]
      "ArrowDown" [:edit :move (if line-key? :file-end :down) shift?]
      "Home" [:edit :move (if command? :file-start :line-start) shift?]
      "End" [:edit :move (if command? :file-end :line-end) shift?]
      "PageUp" [:edit :move :page-up shift?]
      "PageDown" [:edit :move :page-down shift?]
      "Backspace" [:edit :delete (if word? :word-left :left)]
      "Delete" [:edit :delete (if word? :word-right :right)]
      "Enter" (if-let [scope (evaluation-scope event)] [:evaluate scope] [:edit :break-line])
      "Tab" (when-not command? (if shift? [:edit :outdent] [:tab]))
      "Escape" [:end-editing]
      "F3" [:find-step (if shift? :previous :next)]
      (cond
        (and shift? (.-altKey event) (not command?) (= "KeyF" (.-code event))) [:format-code :file]
        ;; Cmd+Option+F on macOS, where Cmd+H hides the app.
        (and on-mac? command? (.-altKey event) (= "KeyF" (.-code event))) [:open-find {:replace? true}]
        (and command? (not (.-altKey event)))
        (case typed-key
          "z" (if shift? [:edit :redo] [:edit :undo])
          "y" (when-not on-mac? [:edit :redo])
          "a" [:edit :select-all]
          "s" [:save-file]
          "/" [:edit :comment]
          "f" [:open-find {:replace? false}]
          "h" (when-not on-mac? [:open-find {:replace? true}])
          "g" (when on-mac? [:find-step (if shift? :previous :next)])
          nil)))))

(defn- chord-start?
  "Ctrl+Alt+C, unless it types a character, as AltGr+C does on some keyboards."
  [^js event on-mac?]
  (and (.-ctrlKey event) (.-altKey event) (not (.-shiftKey event)) (not (.-metaKey event))
       (= "KeyC" (.-code event))
       (or on-mac? (= "c" (string/lower-case (.-key event))))))

(defn- chord-edit [^js event]
  (cond
    (= "Enter" (.-key event)) [:evaluate (if (.-shiftKey event) :file-with-requires :file)]
    (and (.-ctrlKey event) (.-altKey event) (= "KeyD" (.-code event))) [:interrupt-evaluations]))

(defn- modifier-only? [^js event]
  (contains? #{"Control" "Alt" "AltGraph" "Shift" "Meta"} (.-key event)))

(defn- mirror!
  "Selects what copy and cut should take: the selection, or else the caret's line."
  [^js area buffer]
  (let [held (if (editing-state/selected? buffer)
               (editing-state/selected-text buffer)
               (str (get (:lines buffer) (first (:caret buffer)) "") "\n"))]
    (when (not= held (.-value area))
      (set! (.-value area) held))
    (.setSelectionRange area 0 (count held))))

(defn focused? [{:keys [^js area]}]
  (identical? area (.-activeElement js/document)))

(defn focus! [{:keys [^js area]}]
  (.focus area #js {:preventScroll true}))

(defn- take-key! [^js event]
  (.preventDefault event)
  (.stopPropagation event))

(defn- end-chord! [dispatch typing]
  (when (:chord-waiting? @typing)
    (swap! typing assoc :chord-waiting? false)
    (dispatch [:chord nil])))

(defn- key-down! [dispatch typing ^js event]
  (let [{:keys [composing? chord-waiting?]} @typing
        on-mac? (mac?)]
    (cond
      (or composing? (composing-key? event)) nil

      ;; The second key belongs to the chord, as in VS Code.
      chord-waiting?
      (when-not (modifier-only? event)
        (take-key! event)
        (end-chord! dispatch typing)
        (some-> (chord-edit event) dispatch))

      (chord-start? event on-mac?)
      (do (take-key! event)
          (swap! typing assoc :chord-waiting? true)
          (dispatch [:chord "Ctrl+Alt+C"]))

      :else
      (when-let [edit (key-edit event on-mac?)]
        (take-key! event)
        (dispatch edit)))))

(defn create-input
  "Whatever it holds stays selected, so its value after typing is what was typed."
  [^js container dispatch current-buffer]
  (let [^js area (dom/element [:textarea.edit-input {:aria-label "Edit code"
                                                     :spellcheck "false"
                                                     :autocomplete "off"
                                                     :autocapitalize "off"
                                                     :wrap "off"
                                                     :tabindex "-1"}])
        typing (atom {:composing? false :chord-waiting? false :place nil})
        typed! (fn [text]
                 (when (seq text) (dispatch [:edit :type text]))
                 (when-let [buffer (current-buffer)] (mirror! area buffer)))
        clipboard! (fn [^js event]
                     (.preventDefault event)
                     (.setData (.-clipboardData event) "text/plain" (.-value area)))]
    (.addEventListener area "keydown" #(key-down! dispatch typing %))
    (.addEventListener area "blur" (fn [_] (end-chord! dispatch typing)))
    (.addEventListener area "input"
                       (fn [_] (when-not (:composing? @typing) (typed! (.-value area)))))
    (.addEventListener area "compositionstart" (fn [_] (swap! typing assoc :composing? true)))
    (.addEventListener area "compositionend"
                       (fn [^js event]
                         (swap! typing assoc :composing? false)
                         (typed! (.-data event))))
    (.addEventListener area "copy"
                       (fn [^js event]
                         (when (current-buffer) (clipboard! event))))
    (.addEventListener area "cut"
                       (fn [^js event]
                         (when-let [buffer (current-buffer)]
                           (clipboard! event)
                           ;; Without a selection, cut takes the caret's line.
                           (when-not (editing-state/selected? buffer)
                             (dispatch [:edit :select-line (:caret buffer)]))
                           (dispatch [:edit :cut]))))
    (.addEventListener area "paste"
                       (fn [^js event]
                         (.preventDefault event)
                         (let [text (.getData (.-clipboardData event) "text/plain")]
                           (when (seq text) (dispatch [:edit :paste text])))))
    (.appendChild container area)
    {:area area :typing typing}))

(defn sync-input!
  "Takes the keyboard when the caret comes to another text."
  [{:keys [^js area typing] :as input} {:keys [editing] :as state}]
  (let [{:keys [composing?] place-before :place} @typing
        buffer (shown/edited-buffer state)
        place (when buffer (select-keys editing [:path :piece]))]
    (cond
      buffer
      (do (when-not composing? (mirror! area buffer))
          (when (not= place place-before)
            (focus! input)))

      place-before
      (do (set! (.-value area) "")
          (.blur area)))
    (swap! typing assoc :place place)))

(defn place!
  "So input methods open beside the caret."
  [{:keys [^js area]} [x y] line-pixels]
  (let [style (.-style area)]
    (set! (.-left style) (str (js/Math.round x) "px"))
    (set! (.-top style) (str (js/Math.round (- y (* 0.5 line-pixels))) "px"))
    (set! (.-fontSize style) (str (max 8 (js/Math.round (* 0.8 line-pixels))) "px"))))
