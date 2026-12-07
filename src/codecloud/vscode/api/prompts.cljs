(ns codecloud.vscode.api.prompts
  "Messages, pickers, input boxes, and confirmations, with the output
  channel, the status bar, and the clipboard."
  (:require [codecloud.vscode.api :as api]))

(defn info-message
  "Shows an information message; resolves to the chosen button's label,
  or nil when dismissed."
  [text & choices]
  (.then (.apply (.-showInformationMessage (.-window api/vscode)) (.-window api/vscode) (into-array (cons text choices)))
         #(when % %)))

(defn status-message! [text milliseconds]
  (.setStatusBarMessage (.-window api/vscode) text milliseconds))

(defn status-message-while!
  "Shows `text` in the status bar until `promise` settles, returning the
  promise."
  [text promise]
  (.setStatusBarMessage (.-window api/vscode) text promise)
  promise)

(defn pick-folder [starting-path button-label]
  (.then (.showOpenDialog (.-window api/vscode)
                          #js {:canSelectFiles false
                               :canSelectFolders true
                               :canSelectMany false
                               :defaultUri (when starting-path (api/file-uri starting-path))
                               :openLabel button-label})
         (fn [^js chosen] (when (and chosen (pos? (.-length chosen))) (api/uri-path (aget chosen 0))))))

(defn quick-pick
  "Offers `items`, each {:label :description :value}; resolves to the
  chosen item's :value or nil."
  [items placeholder]
  (.then (.showQuickPick (.-window api/vscode)
                         (clj->js (map-indexed (fn [index {:keys [label description]}]
                                                 {:label label :description (or description "") :index index})
                                               items))
                         #js {:placeHolder placeholder})
         (fn [^js chosen] (when chosen (:value (nth items (.-index chosen)))))))

(defn choose
  "Offers `items` under `title`, each {:label :description :detail
  :value} or {:separator label}, with `placeholder` in the filter box;
  resolves to the chosen item's :value or nil."
  [title placeholder items]
  (let [separator-kind (.. api/vscode -QuickPickItemKind -Separator)]
    (.then (.showQuickPick (.-window api/vscode)
                           (clj->js (map-indexed (fn [index {:keys [separator label description detail]}]
                                                   (if separator
                                                     {:label separator :kind separator-kind}
                                                     {:label label :description (or description "") :detail detail :index index}))
                                                 items))
                           #js {:title title :placeHolder placeholder :matchOnDescription true})
           (fn [^js chosen] (when chosen (:value (nth items (.-index chosen))))))))

(defn choose-from
  "Offers the items `items-task` resolves to, as `choose` offers items,
  showing the picker busy until they arrive; resolves to the chosen
  item's :value or nil."
  [title placeholder items-task]
  (let [separator-kind (.. api/vscode -QuickPickItemKind -Separator)
        arrived (atom [])]
    (.then (.showQuickPick (.-window api/vscode)
                           (.then items-task
                                  (fn [items]
                                    (reset! arrived (vec items))
                                    (clj->js (map-indexed (fn [index {:keys [separator label description detail]}]
                                                            (if separator
                                                              {:label separator :kind separator-kind}
                                                              {:label label :description (or description "") :detail detail :index index}))
                                                          items))))
                           #js {:title title :placeHolder placeholder :matchOnDescription true})
           (fn [^js chosen] (when chosen (:value (nth @arrived (.-index chosen))))))))

(defn input-box
  "Asks for one line of text, hidden when `password?`, resolving to it or
  nil. `validate` says why a value cannot be taken, and `selection`
  selects part of `value`."
  [{:keys [title prompt placeholder value password? validate selection]}]
  (.then (.showInputBox (.-window api/vscode)
                        (clj->js (cond-> {:title title :prompt prompt :placeHolder (or placeholder "") :value (or value "")
                                          :password (boolean password?) :ignoreFocusOut true}
                                   selection (assoc :valueSelection selection)
                                   validate (assoc :validateInput (fn [text] (or (validate text) js/undefined))))))
         #(when (some? %) %)))

(defn confirm
  "Asks `question` in a modal dialog explained by `detail`, with one
  `action` button; resolves to true when the action is chosen."
  [question detail action]
  (.then (.showWarningMessage (.-window api/vscode) question #js {:modal true :detail detail} action)
         #(= action %)))

(defn warning-message
  "Shows a warning; resolves to the chosen button's label, or nil."
  [text & choices]
  (.then (.apply (.-showWarningMessage (.-window api/vscode)) (.-window api/vscode) (into-array (cons text choices)))
         #(when % %)))

(defn output-channel [channel-name]
  (.createOutputChannel (.-window api/vscode) channel-name))

(defn append-line! [^js channel text]
  (.appendLine channel text))

(defn show-channel!
  "Shows an output channel without taking the keyboard from the editor."
  [^js channel]
  (.show channel true))

(defn write-clipboard!
  "Puts `text` on the clipboard; resolves once it is there."
  [text]
  (.writeText (.. api/vscode -env -clipboard) text))

(defn status-bar-item
  "A status bar item on the right, hidden until shown; `priority` places
  it among the others there."
  [item-id item-name priority]
  (let [^js item (.createStatusBarItem (.-window api/vscode) item-id (.. api/vscode -StatusBarAlignment -Right) priority)]
    (set! (.-name item) item-name)
    item))

(defn show-status! [^js item {:keys [text tooltip command]}]
  (set! (.-text item) text)
  (set! (.-tooltip item) tooltip)
  (set! (.-command item) command)
  (.show item))

(defn hide-status! [^js item]
  (.hide item))

(defn pick-file
  "Asks for one file under `starting-path` whose extension is among
  `extensions`; resolves to its path or nil."
  [starting-path filter-label extensions]
  (.then (.showOpenDialog (.-window api/vscode)
                          #js {:canSelectFiles true
                               :canSelectFolders false
                               :canSelectMany false
                               :defaultUri (api/file-uri starting-path)
                               :filters (clj->js {filter-label extensions})
                               :openLabel "Show in the Cloud"})
         (fn [^js chosen] (when (and chosen (pos? (.-length chosen))) (api/uri-path (aget chosen 0))))))
