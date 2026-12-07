(ns codecloud.vscode.api.documents
  "Text documents and notebooks, read, edited, and saved, and the events
  their changes raise."
  (:require [codecloud.vscode.api :as api]
            [codecloud.vscode.api.theme :as theme]))

(defn open-document [file-path]
  (.openTextDocument (.-workspace api/vscode) (api/file-uri file-path)))

(defn document-text [^js document]
  (.getText document))

(defn document-path [^js document]
  (.. document -uri -fsPath))

(defn document-dirty? [^js document]
  (.-isDirty document))

(defn crlf-document? [^js document]
  (= (.-eol document) (.. api/vscode -EndOfLine -CRLF)))

(defn- zero-based-range [[line column end-line end-column]]
  (let [Position (.-Position api/vscode)]
    (new (.-Range api/vscode) (Position. line column) (Position. end-line end-column))))

(defn text-in-range
  "Text of a document within `span`, zero-based [line column end-line
  end-column]."
  [^js document span]
  (.getText document (zero-based-range span)))

(defn replace-range!
  "Replaces a zero-based `span` of a document with `text`, leaving it
  unsaved, as typing in an editor does. Resolves to true once applied."
  [^js document span text]
  (let [WorkspaceEdit (.-WorkspaceEdit api/vscode)
        ^js edit (WorkspaceEdit.)]
    (.replace edit (.-uri document) (zero-based-range span) text)
    (.applyEdit (.-workspace api/vscode) edit)))

(defn save-document! [^js document]
  (.save document))

(defn- apply-and-save! [^js edit ^js document]
  (.then (.applyEdit (.-workspace api/vscode) edit)
         (fn [applied?] (if applied? (.save document) false))))

(defn insert-and-save!
  "Inserts text at a one-based position and saves the file. Resolves to
  true when both succeed."
  [^js document line column text]
  (let [WorkspaceEdit (.-WorkspaceEdit api/vscode)
        ^js edit (WorkspaceEdit.)]
    (.insert edit (.-uri document) (api/position line column) text)
    (apply-and-save! edit document)))

(defn on-document-change!
  "Calls `handler` with each document whose text or unsaved state changes,
  and whether its text changed."
  [handler]
  (.onDidChangeTextDocument (.-workspace api/vscode)
                            (fn [^js event] (handler (.-document event) (pos? (.. event -contentChanges -length))))))

(defn notebook-cells
  "Resolves to the notebook's cells at `file-path` as VS Code reads them,
  unsaved changes included, each {:markup? :language :source :outputs}, an
  output mapping each kind, such as text/html, to its bytes."
  [file-path]
  (.then (.openNotebookDocument (.-workspace api/vscode) (api/file-uri file-path))
         (fn [^js notebook]
           (mapv (fn [^js cell]
                   (let [^js document (.-document cell)]
                     {:markup? (= (.. api/vscode -NotebookCellKind -Markup) (.-kind cell))
                      :language (.-languageId document)
                      :source (.getText document)
                      :outputs (mapv (fn [^js output]
                                       (into {} (map (fn [^js item] [(.-mime item) (.-data item)])) (.-items output)))
                                     (.-outputs cell))}))
                 (.getCells notebook)))))

(defn on-notebook-change!
  "Calls `handler` with the path of each notebook whose cells or outputs
  change."
  [handler]
  (.onDidChangeNotebookDocument (.-workspace api/vscode) (fn [^js event] (handler (.. event -notebook -uri -fsPath)))))

(defn unsaved-texts
  "Map of the path of each file open with unsaved changes to its text."
  []
  (into {}
        (keep (fn [^js document]
                (when (and (.-isDirty document) (api/on-disk? (.-uri document)))
                  [(.. document -uri -fsPath) (.getText document)])))
        (array-seq (.. api/vscode -workspace -textDocuments))))

(defn on-document-save! [handler]
  (.onDidSaveTextDocument (.-workspace api/vscode) handler))

(defn- edit-reason
  "What an edit to a document did beyond changing its text, :undo or :redo
  when it undid or redid an earlier edit, else nil."
  [^js event]
  (let [^js reasons (.-TextDocumentChangeReason api/vscode)
        reason (.-reason event)]
    (cond
      (and reasons (some? reason) (= reason (.-Undo reasons))) :undo
      (and reasons (some? reason) (= reason (.-Redo reasons))) :redo
      :else nil)))

(defn on-document-edit!
  "Calls `handler` with each document on disk whose text changes and
  {:reason :spans}, each span the one-based first and last line a change
  covers in the new text."
  [handler]
  (.onDidChangeTextDocument (.-workspace api/vscode)
                            (fn [^js event]
                              (let [^js document (.-document event)
                                    changes (array-seq (.-contentChanges event))]
                                (when (and (seq changes) (api/on-disk? (.-uri document)))
                                  (handler document
                                           {:reason (edit-reason event)
                                            :spans (mapv (fn [^js change]
                                                           (let [first-line (inc (.. change -range -start -line))]
                                                             [first-line (+ first-line (count (re-seq #"\n" (.-text change))))]))
                                                         changes)}))))))

(defn on-document-will-save!
  "Calls `handler` with each document on disk VS Code is about to save,
  before formatters and other save actions run."
  [handler]
  (.onWillSaveTextDocument (.-workspace api/vscode)
                           (fn [^js event]
                             (when (api/on-disk? (.. event -document -uri))
                               (handler (.-document event))))))

(defn on-document-open!
  "Calls `handler` with each document on disk VS Code opens."
  [handler]
  (.onDidOpenTextDocument (.-workspace api/vscode)
                          (fn [^js document]
                            (when (api/on-disk? (.-uri document))
                              (handler document)))))

(defn on-document-close!
  "Calls `handler` with each document on disk VS Code closes."
  [handler]
  (.onDidCloseTextDocument (.-workspace api/vscode)
                           (fn [^js document]
                             (when (api/on-disk? (.-uri document))
                               (handler document)))))

(defn open-documents
  "The documents on disk VS Code holds open."
  []
  (filterv #(api/on-disk? (.-uri ^js %)) (array-seq (.. api/vscode -workspace -textDocuments))))

(defn format-edits
  "Resolves to the edits the editor's formatter makes to `document`, each
  {:range :text} zero-based, for lines `start-line` to `end-line`, or the
  whole document when they are nil."
  [^js document start-line end-line]
  (let [language-id (.-languageId document)
        options #js {:tabSize (theme/editor-setting language-id "tabSize" 2)
                     :insertSpaces (theme/editor-setting language-id "insertSpaces" true)}
        requested (if start-line
                    (let [last-line (min end-line (dec (.-lineCount document)))]
                      (api/execute-command "vscode.executeFormatRangeProvider" (.-uri document)
                                           (zero-based-range [start-line 0 last-line (.. document (lineAt last-line) -text -length)])
                                           options))
                    (api/execute-command "vscode.executeFormatDocumentProvider" (.-uri document) options))]
    (.then requested
           (fn [^js edits]
             (mapv (fn [^js edit]
                     (let [^js edit-range (.-range edit)]
                       {:range [(.. edit-range -start -line) (.. edit-range -start -character)
                                (.. edit-range -end -line) (.. edit-range -end -character)]
                        :text (.-newText edit)}))
                   (array-seq (or edits #js [])))))))
