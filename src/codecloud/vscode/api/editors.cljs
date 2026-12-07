(ns codecloud.vscode.api.editors
  "Editors and their tabs, carets, selections, and decorations."
  (:require [codecloud.vscode.api :as api]))

(defn active-editor-view
  "What the active editor shows, its :path, :on-disk?, the one-based
  :cursor-line and visible lines, and its :view-column, or nil."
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
  "VS Code's id for the language of the active text editor, or of the
  first visible one while a cloud has focus, or nil."
  []
  (some-> (or (.. api/vscode -window -activeTextEditor)
              (first (.. api/vscode -window -visibleTextEditors)))
          .-document
          .-languageId))

(defn symbol-kind-name
  "The name VS Code gives symbol kind number `kind`, such as Class."
  [kind]
  (aget (.-SymbolKind api/vscode) kind))

(defn show-text-document!
  "Opens the file at `file-path` in `view-column` with the cursor at the
  one-based `line` and `column`, centered in view."
  [file-path line column view-column]
  (let [Selection (.-Selection api/vscode)
        cursor (api/position line column)
        ^js selection (Selection. cursor cursor)]
    (.then (.showTextDocument (.-window api/vscode) (api/file-uri file-path)
                              #js {:viewColumn view-column :selection selection :preview false})
           (fn [^js editor]
             (.revealRange editor selection (.. api/vscode -TextEditorRevealType -InCenter))
             editor))))

(defn open-with! [^js uri view-type view-column]
  (api/execute-command "vscode.openWith" uri view-type #js {:viewColumn view-column :preview false}))

(defn open-as-text!
  "Opens `uri` in the plain text editor beside the current one."
  [^js uri]
  (api/execute-command "vscode.openWith" uri "default" (.. api/vscode -ViewColumn -Beside)))

(defn editor-tabs
  "The tabs of VS Code's editor groups that show files on disk, each
  {:label :path :active? :text?}, :text? true for a text editor's tab, in
  group order."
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

(defn on-tabs-change!
  "Calls `handler` as VS Code's editor tabs open, close, move, or change.
  Returns a disposable."
  [handler]
  (.onDidChangeTabs (.. api/vscode -window -tabGroups) (fn [_] (handler))))

(defn window-focused?
  "True while this VS Code window has the keyboard."
  []
  (boolean (some-> (.. api/vscode -window -state) .-focused)))

(defn active-caret-lines
  "The lines, counted from zero, of both ends of every selection in the
  active editor when it shows `document`, else nil."
  [^js document]
  (let [^js editor (.. api/vscode -window -activeTextEditor)]
    (when (and editor (identical? document (.-document editor)))
      (into []
            (mapcat (fn [^js selection] [(.. selection -active -line) (.. selection -anchor -line)]))
            (array-seq (or (.-selections editor) #js [(.-selection editor)]))))))

(defn on-active-editor-change!
  "Calls `handler` whenever another text editor becomes active."
  [handler]
  (.onDidChangeActiveTextEditor (.-window api/vscode) (fn [_] (handler))))

(defn- editor-selection
  "`editor`'s caret and selection for a file on disk, as {:path :text
  :language-id :line :column :anchor-line :anchor-column}, zero-based, or
  nil."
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

(defn active-editor-selection
  "Where the active text editor's caret and selection are, as
  editor-selection gives them, or nil."
  []
  (editor-selection (.. api/vscode -window -activeTextEditor)))

(defn on-selection-change!
  "Calls `handler` with {:path :line :column :anchor-line :anchor-column},
  counted from zero, whenever the caret or the selection moves in an
  editor showing a file on disk."
  [handler]
  (.onDidChangeTextEditorSelection (.-window api/vscode)
                                   (fn [^js event]
                                     (when-let [moved (editor-selection (.-textEditor event))]
                                       (handler (dissoc moved :text :language-id))))))

(defn on-visible-editors-change!
  "Calls `handler` whenever the text editors in view change."
  [handler]
  (.onDidChangeVisibleTextEditors (.-window api/vscode) (fn [_] (handler))))

(defn line-end-decoration-type
  "A decoration type writing text after the end of a line, in the color
  of the theme color `color-id`."
  [color-id]
  (.createTextEditorDecorationType (.-window api/vscode)
                                   #js {:after #js {:color (let [ThemeColor (.-ThemeColor api/vscode)] (ThemeColor. color-id))
                                                    :margin "0 0 0 1.5em"}
                                        :rangeBehavior (.. api/vscode -DecorationRangeBehavior -ClosedClosed)}))

(defn show-line-ends!
  "Shows `entries`, each {:line :text} with the line counted from zero,
  after the ends of their lines in every visible editor of the file at
  `file-path`, with `decoration-type`, replacing what it showed there."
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
