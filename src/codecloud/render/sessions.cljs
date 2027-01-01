(ns codecloud.render.sessions
  "The view of each REPL and shell session. It moves between the REPL pane
  and the grid with its log, typing, and screen."
  (:require [clojure.string :as string]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.protocol :as protocol]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.grid :as grid]
            [codecloud.render.terminal-view :as terminal-view]
            [codecloud.render.text :as text]
            [codecloud.render.typing :as typing]))

;; A log

(defn- linked
  "Web addresses become links that open in a window."
  [text]
  (let [address-pattern #"https?://[^\s\"'<>]*[^\s\"'<>.,;:!?)\]]"]
    (loop [remaining text
           parts []]
      (if-let [address (re-find address-pattern remaining)]
        (let [start (string/index-of remaining address)]
          (recur (subs remaining (+ start (count address)))
                 (conj parts (subs remaining 0 start) [:a.repl-link {:href "#" :title "Show it in a window"} address])))
        (conj parts remaining)))))

(defn- entry-element
  "Without the line break most output ends with."
  [{:keys [kind text]}]
  (dom/element (into [:div {:class ["repl-line" (str "is-" (name kind))]}]
                     (linked (string/replace text #"\n$" "")))))

(defn- shown-entry [^js log-element entry]
  (let [node (entry-element entry)]
    (.appendChild log-element node)
    {:number (:number entry) :text (:text entry) :node node}))

(defn- sync-log!
  "Grows the last entry, so a stream of output costs little. Follows the
  newest when scrolled to the end."
  [^js log-element shown log]
  (let [following? (dom/at-end? log-element)
        first-number (:number (first log))
        last-number (:number (peek log))
        [dropped kept] (split-with #(< (:number %) (or first-number js/Infinity)) (:rendered @shown))
        rendered! #(swap! shown assoc :rendered %)]
    (if (or (empty? log) (some #(> (:number %) last-number) kept))
      (do (set! (.-textContent log-element) "")
          (rendered! (mapv #(shown-entry log-element %) log)))
      (let [_ (doseq [{:keys [^js node]} dropped] (.remove node))
            grown (if-let [{:keys [number text ^js node]} (last kept)]
                    (let [current (nth log (- number first-number))]
                      (if (= text (:text current))
                        (vec kept)
                        (let [replacement (entry-element current)]
                          (.replaceWith node replacement)
                          (conj (vec (butlast kept)) {:number number :text (:text current) :node replacement}))))
                    [])
            newest-shown (if (seq grown) (:number (peek grown)) (dec first-number))]
        (rendered! (into grown
                         (comp (filter #(> (:number %) newest-shown))
                               (map #(shown-entry log-element %)))
                         log))))
    (when following?
      (dom/scroll-to-end! log-element))))

;; Typing into a log's line

(defn- grow-input! [^js input]
  (let [tallest-pixels 96]
    (dom/fit-height! input tallest-pixels)))

(defn- set-input! [^js input text]
  (set! (.-value input) text)
  (.setSelectionRange input (count text) (count text))
  (grow-input! input))

(defn- recall!
  "`step` is -1 for older and 1 for newer. Keeps what was being typed."
  [^js input shown step]
  (let [{:keys [history draft] at :history-at} @shown
        target (cond
                 (and (nil? at) (neg? step) (seq history)) (dec (count history))
                 (nil? at) nil
                 (neg? step) (max 0 (dec at))
                 (< (inc at) (count history)) (inc at)
                 :else ::draft)]
    (cond
      (= ::draft target) (do (swap! shown assoc :history-at nil) (set-input! input draft))
      (some? target) (do (when (nil? at) (swap! shown assoc :draft (.-value input)))
                         (swap! shown assoc :history-at target)
                         (set-input! input (nth history target))))))

(defn- ready-to-send?
  "In a REPL, once the forms are closed."
  [kind text]
  (or (string/blank? text)
      (= :shell kind)
      (forms-state/complete? (editing-state/text-lines text))))

(defn- on-key-down!
  "Keys it doesn't answer reach VS Code."
  [dispatch tab ^js input shown ^js event]
  (let [text (.-value input)
        start (.-selectionStart input)
        end (.-selectionEnd input)
        typed-key (.-key event)
        answered! (fn []
                    (.preventDefault event)
                    (.stopPropagation event))]
    (cond
      (typing/composing-key? event) nil

      (and (= "Enter" typed-key) (not (.-shiftKey event)) (ready-to-send? (:kind @shown) text))
      (do (answered!)
          ;; An empty line still goes, as Enter at a prompt.
          (dispatch [:repl-submit text tab])
          (swap! shown assoc :history-at nil)
          (set-input! input ""))

      (and (= "ArrowUp" typed-key) (not (string/includes? (subs text 0 start) "\n")))
      (do (answered!) (recall! input shown -1))

      (and (= "ArrowDown" typed-key) (not (string/includes? (subs text end) "\n")))
      (do (answered!) (recall! input shown 1))

      (and (.-ctrlKey event) (= "c" (string/lower-case typed-key)) (= start end))
      (do (answered!) (dispatch [:repl-interrupt tab]))

      (= "Escape" typed-key)
      (do (answered!) (.blur input)))))

(defn- log-view
  "For a REPL, or a shell joined to one of VS Code's terminals."
  [dispatch tab]
  (let [root (dom/element [:div.session-view.is-log
                           [:div.repl-log {:role "log" :aria-label "Output" :tabindex "0"
                                           :on-click (fn [^js event]
                                                       (when-let [^js link (.closest (.-target event) ".repl-link")]
                                                         (.preventDefault event)
                                                         (dispatch [:open-window {:kind :web :source (.-textContent link)}])))}]
                           [:label.repl-entry
                            [:span.repl-prompt]
                            [:textarea.repl-input {:rows "1" :spellcheck "false" :autocomplete "off" :autocapitalize "off"
                                                   :wrap "soft" :aria-label "Input"}]]])
        ^js input (dom/find-in root ".repl-input")
        shown (atom {:kind nil :history [] :history-at nil :draft "" :rendered [] :refocus? false})]
    (.addEventListener input "keydown" #(on-key-down! dispatch tab input shown %))
    (.addEventListener input "input" #(grow-input! input))
    {:kind :log
     :root root
     :input input
     :shown shown}))

(defn- update-log-view!
  [{:keys [^js root ^js input shown]} {:keys [kind status log label] namespace-name :ns :as tab-session} zoom]
  (let [connected? (= :connected status)
        prompt-text (string/trimr (if (= :shell kind) (repl-state/shell-prompt tab-session) (repl-state/prompt namespace-name)))
        placeholder (cond
                      (and (= :shell kind) (= :running status)) "A line for the command running"
                      (= :shell kind) (str "A command for " (or label "the shell"))
                      connected? "Clojure to evaluate"
                      (= :calva (:via tab-session)) "Clojure to evaluate in Calva's REPL"
                      :else "A port, such as 7888")
        ;; While a command runs, typing goes to it, and it prints its own
        ;; prompt.
        prompt-hidden? (if (= :shell kind) (= :running status) (not connected?))]
    (swap! shown assoc :history (:history tab-session []) :kind kind)
    (dom/on-change! shown :line [prompt-text placeholder prompt-hidden? zoom]
                    (fn []
                      (let [^js prompt (dom/find-in root ".repl-prompt")]
                        (dom/set-text! prompt prompt-text)
                        (dom/toggle-class! prompt "is-hidden" prompt-hidden?))
                      (.setAttribute input "placeholder" placeholder)
                      (.setProperty (.-style root) "--session-zoom" (str zoom))))
    (when-not (identical? log (:log @shown))
      (swap! shown assoc :log log)
      (sync-log! (dom/find-in root ".repl-log") shown (or log [])))))

;; A terminal

(defn- terminal-font
  "VS Code's terminal font, or the editor's."
  [state]
  (let [{:keys [family size]} (or (get-in state [:settings :terminal-font]) (camera/editor-font state))]
    {:family (text/code-font-family family)
     :size (if (and (number? size) (pos? size)) size 14)}))

(defn- send-to-host! [{:keys [send!]} message-type fields]
  (send! (protocol/message message-type fields)))

(defn- terminal-session-view
  "For a shell in a pseudoterminal."
  [layer tab state]
  (let [terminal (terminal-view/create {:font (terminal-font state)
                                        :on-input #(send-to-host! layer :view/pty-input {:tab tab :data %})
                                        :on-resize (fn [columns rows]
                                                     (send-to-host! layer :view/pty-resize {:tab tab :columns columns :rows rows}))})
        root (dom/element [:div.session-view.is-terminal (:host terminal)])]
    {:kind :terminal
     :root root
     :terminal terminal
     :shown (atom {:refocus? false})}))

(defn- acknowledge!
  "So a program writing faster than the view draws waits for it."
  [layer tab characters]
  (send-to-host! layer :view/pty-ack {:tab tab :characters characters}))

(defn write!
  "Output for a session without a view yet waits. `replay?` clears the
  terminal first, after a reload."
  [{:keys [state] :as layer} {:keys [tab data replay?]}]
  (if-let [terminal (get-in @state [:views tab :terminal])]
    (do (when replay? (terminal-view/reset-screen! terminal))
        (terminal-view/write! terminal data #(acknowledge! layer tab (count data))))
    (let [most-waiting 262144]
      (swap! state update-in [:waiting tab]
             (fn [waiting]
               (let [joined (str (if replay? "" waiting) data)]
                 (subs joined (max 0 (- (count joined) most-waiting)))))))))

(defn clear! [{:keys [state]} tab]
  (some-> (get-in @state [:views tab :terminal]) terminal-view/clear!))

(defn paste! [{:keys [state]} {:keys [tab text]}]
  (some-> (get-in @state [:views tab :terminal]) (terminal-view/paste! text)))

;; Where each view stands

(defn create-layer
  "`send!` takes messages for the host."
  [dispatch send!]
  (let [layer {:dispatch dispatch
               :send! send!
               ;; :waiting is output for terminals not made yet.
               :state (atom {:views {} :waiting {} :placed nil :pane nil
                             :colors (js/JSON.stringify (terminal-view/theme))})}]
    (.observe (js/MutationObserver. #(dom/on-change! (:state layer) :colors (js/JSON.stringify (terminal-view/theme))
                                                     (fn []
                                                       (doseq [{:keys [terminal]} (vals (:views @(:state layer)))]
                                                         (when terminal (terminal-view/set-theme! terminal))))))
              (.-documentElement js/document)
              #js {:attributes true :attributeFilter #js ["style" "class"]})
    layer))

(defn- made-view [{:keys [dispatch] layer-state :state :as layer} tab kind state]
  (if (= :terminal kind)
    (let [view (terminal-session-view layer tab state)]
      (when-let [waiting (not-empty (get-in @layer-state [:waiting tab]))]
        (swap! layer-state update :waiting dissoc tab)
        (terminal-view/write! (:terminal view) waiting #(acknowledge! layer tab (count waiting))))
      view)
    (log-view dispatch tab)))

(defn- dispose-view! [{:keys [^js root terminal]}]
  (.remove root)
  (when terminal
    (terminal-view/dispose! terminal)))

(defn- holds-focus? [{:keys [^js root]}]
  (boolean (some-> (.-activeElement js/document) (#(.contains root %)))))

(defn- focus-view! [{:keys [terminal ^js input]}]
  (if terminal
    (terminal-view/focus! terminal)
    (when input (.focus input #js {:preventScroll true}))))

(defn- place-view!
  "nil `target` puts the view aside. The focus survives the move."
  [{:keys [^js root terminal shown] :as view} ^js target]
  (when-not (identical? target (.-parentNode root))
    (let [focused? (or (holds-focus? view) (:refocus? @shown))]
      (if target
        (do (.appendChild target root)
            (swap! shown assoc :refocus? false)
            (when terminal (terminal-view/shown! terminal))
            (when focused? (focus-view! view)))
        (do (swap! shown assoc :refocus? focused?)
            (.remove root))))))

(defn- pane-body [app]
  (some-> (get-in app [:hud :panels :repl :root]) (dom/find-in ".repl-body")))

(defn sync!
  "A pane opening or switching tabs takes the focus, unless a page is being edited."
  [{layer-state :state :as layer} app state]
  (let [sessions (get-in state [:repl :sessions])
        bodies (grid/session-bodies app)
        ^js pane (pane-body app)
        {:keys [open? active]} (:repl state)
        [placed-state placed-bodies placed-pane] (:placed @layer-state)]
    (when (or (not (identical? state placed-state)) (not= bodies placed-bodies) (not (identical? pane placed-pane)))
      (swap! layer-state assoc :placed [state bodies pane])
      (doseq [[tab view] (:views @layer-state)
              :when (not (contains? sessions tab))]
        (dispose-view! view)
        (swap! layer-state update :views dissoc tab))
      (doseq [[tab tab-session] sessions]
        (let [kind (if (:terminal? tab-session) :terminal :log)
              existing (get-in @layer-state [:views tab])
              view (if (= kind (:kind existing))
                     existing
                     (let [made (made-view layer tab kind state)]
                       (some-> existing dispose-view!)
                       (swap! layer-state assoc-in [:views tab] made)
                       made))
              {:keys [element zoom]} (get bodies tab)
              target (cond
                       element element
                       (and open? (= tab active)) pane)
              zoom (if element (or zoom 1) 1)]
          (if (= :terminal kind)
            (terminal-view/set-font! (:terminal view) (terminal-font state) zoom)
            (update-log-view! view tab-session zoom))
          (place-view! view target)))
      (let [shown [open? active]]
        (when (and open? (not= shown (:pane @layer-state)) (not (:editing state)) (not (contains? bodies active)))
          (when-let [view (get-in @layer-state [:views active])]
            (js/requestAnimationFrame #(focus-view! view))))
        (swap! layer-state assoc :pane shown)))))
