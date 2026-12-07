(ns codecloud.render.sessions
  "The view of each REPL and shell session, placed in the REPL pane or a
  grid cell and kept aside otherwise, so a moved session keeps its log,
  typing, and screen."
  (:require [clojure.string :as string]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.protocol :as protocol]
            [codecloud.render.camera :as camera]
            [codecloud.render.dom :as dom]
            [codecloud.render.grid :as grid]
            [codecloud.render.terminal-view :as terminal-view]
            [codecloud.render.text :as text]))

;; A log

(defn- linked
  "`text` as strings and links, each web address in it a link that shows
  its page in a window, its last character never closing punctuation."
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
  "An element showing one log entry, without the line break most output
  ends with, its web addresses links."
  [{:keys [kind text]}]
  (dom/element (into [:div {:class ["repl-line" (str "is-" (name kind))]}]
                     (linked (string/replace text #"\n$" "")))))

(defn- shown-entry
  "Appends an element for `entry` to the log, returning what the view
  keeps of it."
  [^js log-element entry]
  (let [node (entry-element entry)]
    (.appendChild log-element node)
    {:number (:number entry) :text (:text entry) :node node}))

(defn- sync-log!
  "Brings the log's elements in line with the log, growing the last entry
  and adding new ones, so a stream of output costs little. Follows the
  newest when scrolled to the end."
  [^js log-element rendered log]
  (let [end-slack 24
        following? (< (- (.-scrollHeight log-element) (.-scrollTop log-element) (.-clientHeight log-element)) end-slack)
        first-number (:number (first log))
        last-number (:number (peek log))
        [dropped kept] (split-with #(< (:number %) (or first-number js/Infinity)) @rendered)]
    (if (or (empty? log) (some #(> (:number %) last-number) kept))
      (do (set! (.-textContent log-element) "")
          (reset! rendered (mapv #(shown-entry log-element %) log)))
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
        (reset! rendered (into grown
                               (comp (filter #(> (:number %) newest-shown))
                                     (map #(shown-entry log-element %)))
                               log))))
    (when following?
      (set! (.-scrollTop log-element) (.-scrollHeight log-element)))))

;; Typing into a log's line

(defn- grow-input! [^js input]
  (let [tallest-pixels 96]
    (dom/fit-height! input tallest-pixels)))

(defn- set-input! [^js input text]
  (set! (.-value input) text)
  (.setSelectionRange input (count text) (count text))
  (grow-input! input))

(defn- recall!
  "Steps through the session's history of sent inputs, `step` -1 back
  and 1 forward, keeping what was being typed to come back to."
  [^js input {:keys [history-at draft]} history step]
  (let [at @history-at
        target (cond
                 (and (nil? at) (neg? step) (seq history)) (dec (count history))
                 (nil? at) nil
                 (neg? step) (max 0 (dec at))
                 (< (inc at) (count history)) (inc at)
                 :else ::draft)]
    (cond
      (= ::draft target) (do (reset! history-at nil) (set-input! input @draft))
      (some? target) (do (when (nil? at) (reset! draft (.-value input)))
                         (reset! history-at target)
                         (set-input! input (nth history target))))))

(defn- ready-to-send?
  "True when Enter should send `text`, as it always does in a shell and
  does in a REPL once its forms are closed."
  [kind text]
  (or (string/blank? text)
      (= :shell kind)
      (forms-state/complete? (editing-state/text-lines text))))

(defn- on-key-down!
  "Answers the keys typed into a log's line for session `tab`, keeping those
  it answers from the cloud and VS Code; other keys reach VS Code's
  keybindings."
  [dispatch tab ^js input {:keys [history-at shown] :as recall-state} ^js event]
  (let [text (.-value input)
        start (.-selectionStart input)
        end (.-selectionEnd input)
        typed-key (.-key event)
        answered! (fn []
                    (.preventDefault event)
                    (.stopPropagation event))]
    (cond
      (and (= "Enter" typed-key) (not (.-shiftKey event)) (ready-to-send? (:kind @shown) text))
      (do (answered!)
          ;; An empty line still goes, as Enter answering a prompt.
          (dispatch [:repl-submit text tab])
          (reset! history-at nil)
          (set-input! input ""))

      (and (= "ArrowUp" typed-key) (not (string/includes? (subs text 0 start) "\n")))
      (do (answered!) (recall! input recall-state (:history @shown) -1))

      (and (= "ArrowDown" typed-key) (not (string/includes? (subs text end) "\n")))
      (do (answered!) (recall! input recall-state (:history @shown) 1))

      (and (.-ctrlKey event) (= "c" (string/lower-case typed-key)) (= start end))
      (do (answered!) (dispatch [:repl-interrupt tab]))

      (= "Escape" typed-key)
      (do (answered!) (.blur input)))))

(defn- log-view
  "The view of a REPL or of a shell joined to one of VS Code's terminals:
  its log and a line to type into."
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
        shown (atom {:history [] :kind nil})
        recall-state {:history-at (atom nil) :draft (atom "") :shown shown}]
    (.addEventListener input "keydown" #(on-key-down! dispatch tab input recall-state %))
    (.addEventListener input "input" #(grow-input! input))
    {:kind :log
     :root root
     :input input
     :refocus? (atom false)
     :shown shown
     :rendered (atom [])
     :synced (atom nil)
     :drawn (atom nil)}))

(defn- update-log-view!
  "Brings a log view in line with its session: its log, its prompt, and
  what its line asks for."
  [{:keys [^js root ^js input shown rendered synced drawn]} {:keys [kind status log label] namespace-name :ns :as tab-session} zoom]
  (let [connected? (= :connected status)
        prompt-text (string/trimr (if (= :shell kind) (repl-state/shell-prompt tab-session) (repl-state/prompt namespace-name)))
        placeholder (cond
                      (and (= :shell kind) (= :running status)) "A line for the command running"
                      (= :shell kind) (str "A command for " (or label "the shell"))
                      connected? "Clojure to evaluate"
                      (= :calva (:via tab-session)) "Clojure to evaluate in Calva's REPL"
                      :else "A port, such as 7888")
        ;; While a command runs, what is typed goes to it, which prints its own prompt.
        prompt-hidden? (if (= :shell kind) (= :running status) (not connected?))
        wanted [prompt-text placeholder prompt-hidden? zoom]]
    (reset! shown {:history (:history tab-session []) :kind kind})
    (when (not= wanted @drawn)
      (reset! drawn wanted)
      (let [^js prompt (dom/find-in root ".repl-prompt")]
        (dom/set-text! prompt prompt-text)
        (dom/toggle-class! prompt "is-hidden" prompt-hidden?))
      (.setAttribute input "placeholder" placeholder)
      (.setProperty (.-style root) "--session-zoom" (str zoom)))
    (when-not (identical? log @synced)
      (reset! synced log)
      (sync-log! (dom/find-in root ".repl-log") rendered (or log [])))))

;; A terminal

(defn- terminal-font
  "The font a terminal draws in: VS Code's terminal font, or the
  editor's, as {:family :size}."
  [state]
  (let [{:keys [family size]} (or (get-in state [:settings :terminal-font]) (camera/editor-font state))]
    {:family (text/code-font-family family)
     :size (if (and (number? size) (pos? size)) size 14)}))

(defn- send-to-host! [{:keys [send!]} message-type fields]
  (send! (protocol/message message-type fields)))

(defn- terminal-session-view
  "The view of a shell running in a pseudoterminal: a terminal whose keys
  go to the host and whose size the host's pseudoterminal takes."
  [layer tab state]
  (let [terminal (terminal-view/create {:font (terminal-font state)
                                        :on-input #(send-to-host! layer :view/pty-input {:tab tab :data %})
                                        :on-resize (fn [columns rows]
                                                     (send-to-host! layer :view/pty-resize {:tab tab :columns columns :rows rows}))})
        root (dom/element [:div.session-view.is-terminal (:host terminal)])]
    {:kind :terminal
     :root root
     :terminal terminal
     :refocus? (atom false)}))

(defn- acknowledge!
  "Tells the host the terminal drew `characters` more of its output, so a
  program writing faster than the view draws waits for it."
  [layer tab characters]
  (send-to-host! layer :view/pty-ack {:tab tab :characters characters}))

(defn write!
  "Writes output from the host to the terminal of session `tab`, first
  clearing it for output replayed after the view reloaded. Output for a
  session whose view is still to come waits for it."
  [{:keys [views pending] :as layer} {:keys [tab data replay?]}]
  (if-let [{:keys [terminal]} (when (= :terminal (:kind (get @views tab))) (get @views tab))]
    (do (when replay? (terminal-view/reset-screen! terminal))
        (terminal-view/write! terminal data #(acknowledge! layer tab (count data))))
    (let [most-waiting 262144]
      (swap! pending update tab (fn [waiting]
                                  (let [joined (str (if replay? "" waiting) data)]
                                    (subs joined (max 0 (- (count joined) most-waiting)))))))))

(defn clear!
  "Clears the screen of session `tab`'s terminal."
  [{:keys [views]} tab]
  (when-let [{:keys [terminal]} (get @views tab)]
    (when terminal
      (terminal-view/clear! terminal))))

;; Where each view stands

(defn create-layer
  "The views of the sessions, none yet. `dispatch` takes the view's events
  and `send!` messages for the host. A theme change on the root element
  recolors every terminal."
  [dispatch send!]
  (let [layer {:dispatch dispatch
               :send! send!
               :views (atom {})
               :pending (atom {})
               :placed (atom nil)
               :pane-shown (atom nil)}
        colors-shown (atom (js/JSON.stringify (terminal-view/theme)))]
    (.observe (js/MutationObserver. (fn []
                                      (let [colors (js/JSON.stringify (terminal-view/theme))]
                                        (when (not= colors @colors-shown)
                                          (reset! colors-shown colors)
                                          (doseq [[_tab {:keys [terminal]}] @(:views layer)]
                                            (when terminal (terminal-view/set-theme! terminal)))))))
              (.-documentElement js/document)
              #js {:attributes true :attributeFilter #js ["style" "class"]})
    layer))

(defn- made-view
  "A new view of session `tab` of `kind`, :terminal or :log, a terminal
  taking the output that waited for it."
  [{:keys [dispatch pending] :as layer} tab kind state]
  (if (= :terminal kind)
    (let [view (terminal-session-view layer tab state)]
      (when-let [waiting (not-empty (get @pending tab))]
        (swap! pending dissoc tab)
        (terminal-view/write! (:terminal view) waiting #(acknowledge! layer tab (count waiting))))
      view)
    (log-view dispatch tab)))

(defn- dispose-view! [{:keys [^js root terminal]}]
  (.remove root)
  (when terminal
    (terminal-view/dispose! terminal)))

(defn- holds-focus? [{:keys [^js root]}]
  (boolean (some-> (.-activeElement js/document) (#(.contains root %)))))

(defn focus-view!
  "Gives the keyboard to a session's view: its terminal or its line."
  [{:keys [terminal ^js input]}]
  (if terminal
    (terminal-view/focus! terminal)
    (when input (.focus input #js {:preventScroll true}))))

(defn- place-view!
  "Puts a view in the element `target`, or aside when nil, keeping the
  keyboard on it through the move, and brings a terminal up to date once it
  stands in the page."
  [{:keys [^js root terminal refocus?] :as view} ^js target]
  (when-not (identical? target (.-parentNode root))
    (let [focused? (or (holds-focus? view) @refocus?)]
      (if target
        (do (.appendChild target root)
            (reset! refocus? false)
            (when terminal (terminal-view/shown! terminal))
            (when focused? (focus-view! view)))
        (do (reset! refocus? focused?)
            (.remove root))))))

(defn- pane-body [app]
  (some-> (get-in app [:hud :panels :repl :root]) (dom/find-in ".repl-body")))

(defn sync!
  "Brings the views in line with the sessions: one per session, of the right
  kind, current, and in its grid cell or the pane showing its tab. A pane
  opening or switching tabs focuses its view unless a page is edited."
  [{:keys [views placed pane-shown] :as layer} app state]
  (let [sessions (get-in state [:repl :sessions])
        bodies (grid/session-bodies app)
        ^js pane (pane-body app)
        {:keys [open? active]} (:repl state)
        [placed-state placed-bodies placed-pane] @placed]
    (when (or (not (identical? state placed-state)) (not= bodies placed-bodies) (not (identical? pane placed-pane)))
      (reset! placed [state bodies pane])
      (doseq [[tab view] @views
              :when (not (contains? sessions tab))]
        (dispose-view! view)
        (swap! views dissoc tab))
      (doseq [[tab tab-session] sessions]
        (let [kind (if (:terminal? tab-session) :terminal :log)
              existing (get @views tab)
              view (if (= kind (:kind existing))
                     existing
                     (let [made (made-view layer tab kind state)]
                       (some-> existing dispose-view!)
                       (swap! views assoc tab made)
                       made))
              {:keys [element zoom]} (get bodies tab)
              target (cond
                       element element
                       (and open? (= tab active)) pane
                       :else nil)
              zoom (if element (or zoom 1) 1)]
          (if (= :terminal kind)
            (terminal-view/set-font! (:terminal view) (terminal-font state) zoom)
            (update-log-view! view tab-session zoom))
          (place-view! view target)))
      (let [shown [open? active]]
        (when (and open? (not= shown @pane-shown) (not (:editing state)) (not (contains? bodies active)))
          (when-let [view (get @views active)]
            (js/requestAnimationFrame #(focus-view! view))))
        (reset! pane-shown shown)))))

(defn shown-in-grid?
  "True while the grid shows session `tab`, as the pane says in its place."
  [state tab]
  (contains? (windows-state/shown-session-ids state) tab))
