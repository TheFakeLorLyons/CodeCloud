(ns codecloud.vscode.api.editors
  "Editors, their tabs, carets, and decorations."
  (:require [codecloud.vscode.api :as api]))

(defn active-editor-view
  "Its :path, :on-disk?, one-based :cursor-line and visible lines, and
  :view-column, or nil."
  []
  (when-let [^js editor (.. api/vscode -window -activeTextEditor)]
    (let [^js document (.-document editor)
          ^js visible (first (.-visibleRanges editor))]
      {:path (.. document -uri -fsPath)
       :on-disk? (api/on-disk? (.-uri document))
       :cursor-line (inc (.. editor -selection -active -line))
       :first-visible-line (if visible (inc (.. visible -start -line)) 1)
       :last-visible-line (if visible (inc (.. visible -end -line)) 1)
       :view-column (.-viewColumn editor)})))

(defn active-notebook-path
  []
  (some-> (.. api/vscode -window -activeNotebookEditor) .-notebook .-uri .-fsPath))

(defn editor-language-id
  "Of the active editor, or the first visible one while a cloud has the focus."
  []
  (some-> (or (.. api/vscode -window -activeTextEditor)
              (first (.. api/vscode -window -visibleTextEditors)))
          .-document
          .-languageId))

(defn symbol-kind-name
  "Such as Class."
  [kind]
  (aget (.-SymbolKind api/vscode) kind))

(defn show-document-at!
  "One-based, centered in view."
  [^js uri line column view-column]
  (let [Selection (.-Selection api/vscode)
        cursor (api/position line column)
        ^js selection (Selection. cursor cursor)]
    (.then (.showTextDocument (.-window api/vscode) uri
                              #js {:viewColumn view-column :selection selection :preview false})
           (fn [^js editor]
             (.revealRange editor selection (.. api/vscode -TextEditorRevealType -InCenter))
             editor))))

(defn show-text-document! [file-path line column view-column]
  (show-document-at! (api/file-uri file-path) line column view-column))

(defn show-beside! [file-path line column]
  (show-text-document! file-path line column (.. api/vscode -ViewColumn -Beside)))

(defn open-with! [^js uri view-type view-column]
  (api/execute-command "vscode.openWith" uri view-type #js {:viewColumn view-column :preview false}))

(defn open-as-text! [^js uri]
  (api/execute-command "vscode.openWith" uri "default" (.. api/vscode -ViewColumn -Beside)))

(defn editor-tabs
  "[{:label :path :active? :text?}] for files on disk, in order."
  []
  (for [^js group (.. api/vscode -window -tabGroups -all)
        ^js tab (.-tabs group)
        :let [^js input (.-input tab)
              ^js uri (some-> input .-uri)]
        :when (and uri (api/on-disk? uri))]
    {:label (.-label tab)
     :path (.-fsPath uri)
     :active? (boolean (and (.-isActive tab) (.-isActive group)))
     :text? (instance? (.-TabInputText api/vscode) input)}))

(defn on-tabs-change! [handler]
  (.onDidChangeTabs (.. api/vscode -window -tabGroups) (fn [_] (handler))))

(defn window-focused? []
  (boolean (some-> (.. api/vscode -window -state) .-focused)))

(defn active-caret-lines
  "Zero-based, both ends of every selection, or nil when `document` isn't active."
  [^js document]
  (let [^js editor (.. api/vscode -window -activeTextEditor)]
    (when (and editor (identical? document (.-document editor)))
      (into []
            (mapcat (fn [^js selection] [(.. selection -active -line) (.. selection -anchor -line)]))
            (array-seq (or (.-selections editor) #js [(.-selection editor)]))))))

(defn on-active-editor-change! [handler]
  (.onDidChangeActiveTextEditor (.-window api/vscode) (fn [_] (handler))))

(defn- editor-selection
  "{:path :text :language-id :line :column :anchor-line :anchor-column},
  zero-based, or nil."
  [^js editor]
  (when editor
    (let [^js document (.-document editor)
          ^js selection (.-selection editor)]
      (when (api/on-disk? (.-uri document))
        {:path (.. document -uri -fsPath)
         :text (.getText document)
         :language-id (.-languageId document)
         :line (.. selection -active -line)
         :column (.. selection -active -character)
         :anchor-line (.. selection -anchor -line)
         :anchor-column (.. selection -anchor -character)}))))

(defn active-editor-selection []
  (editor-selection (.. api/vscode -window -activeTextEditor)))

(defn on-selection-change!
  "`handler` takes {:path :line :column :anchor-line :anchor-column}, zero-based."
  [handler]
  (.onDidChangeTextEditorSelection (.-window api/vscode)
                                   (fn [^js event]
                                     (when-let [moved (editor-selection (.-textEditor event))]
                                       (handler (dissoc moved :text :language-id))))))

(defn on-visible-editors-change! [handler]
  (.onDidChangeVisibleTextEditors (.-window api/vscode) (fn [_] (handler))))

(defn line-end-decoration-type
  "Text after the end of a line."
  [color-id]
  (.createTextEditorDecorationType (.-window api/vscode)
                                   #js {:after #js {:color (let [ThemeColor (.-ThemeColor api/vscode)] (ThemeColor. color-id))
                                                    :margin "0 0 0 1.5em"}
                                        :rangeBehavior (.. api/vscode -DecorationRangeBehavior -ClosedClosed)}))

(defn show-line-ends!
  "`entries` are {:line :text}, zero-based, and replace those shown before."
  [file-path decoration-type entries]
  (doseq [^js editor (array-seq (.. api/vscode -window -visibleTextEditors))
          :let [^js document (.-document editor)]
          :when (= file-path (.. document -uri -fsPath))]
    (.setDecorations editor decoration-type
                     (into-array
                      (keep (fn [{:keys [line text]}]
                              (when (< line (.-lineCount document))
                                (let [line-end (.. document (lineAt line) -range -end)]
                                  #js {:range (new (.-Range api/vscode) line-end line-end)
                                       :renderOptions #js {:after #js {:contentText text}}})))
                            entries)))))
