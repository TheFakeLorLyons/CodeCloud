(ns codecloud.vscode.editor-evaluation
  "Evaluation from VS Code's editors through a cloud's REPL. Results show
  after their code until the file changes."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.api.editors :as editors]))

(defn create []
  (atom {:requests-made 0 :pending {} :results {} :decorations nil}))

(def ^:private result-colors
  "Theme colors."
  {:pending "editorCodeLens.foreground"
   :value "editorCodeLens.foreground"
   :error "editorError.foreground"})

(defn- decorations! [results]
  (or (:decorations @results)
      (let [made (update-vals result-colors editors/line-end-decoration-type)]
        (swap! results assoc :decorations made)
        made)))

(defn- shown-text
  "One line, cut short when long."
  [{:keys [status text]}]
  (let [longest-shown 120
        one-line (string/replace (str text) #"\s*\n\s*" " ")
        clipped (if (> (count one-line) longest-shown) (str (subs one-line 0 longest-shown) "…") one-line)]
    (case status
      :pending "…"
      :value (str "=> " clipped)
      clipped)))

(defn- tell-keybindings!
  "Escape clears results only where one shows."
  [results]
  (let [active-path (:path (editors/active-editor-view))]
    (api/set-context! "codecloud.hasInlineResults"
                      (boolean (and active-path (seq (get-in @results [:results active-path])))))))

(defn- show-file! [results file-path]
  (let [by-line (get-in @results [:results file-path])]
    (doseq [[kind decoration-type] (decorations! results)]
      (editors/show-line-ends! file-path decoration-type
                               (for [[line result] by-line
                                     :when (= kind (:status result))]
                                 {:line line :text (shown-text result)})))
    (tell-keybindings! results)))

(defn clear!
  "Replies still to come show nothing."
  [results]
  (let [file-paths (keys (:results @results))]
    (swap! results assoc :results {})
    (doseq [file-path file-paths]
      (show-file! results file-path))))

(defn request
  "The evaluation with its :scope, :path, and zero-based :result-line, or
  {:notice}."
  [scope]
  (if-let [{:keys [path text language-id line column anchor-line anchor-column]} (editors/active-editor-selection)]
    (if (not= "clojure" language-id)
      {:notice "Only Clojure files evaluate in the REPL."}
      (let [lines (editing-state/text-lines (source/normalize-text text))
            found (repl-state/evaluation {:lines lines :caret [line column] :anchor [anchor-line anchor-column] :language :clojure
                                          :path path}
                                         scope)
            [start-line] (:start found)
            [end-line end-column] (:end found)]
        (if (:notice found)
          found
          (assoc found
                 :scope scope
                 :path path
                 ;; A selection of whole lines ends at the start of the next.
                 :result-line (if (and (zero? end-column) (> end-line start-line)) (dec end-line) end-line)))))
    {:notice "Put the caret in a Clojure file in an editor to evaluate from it."}))

(defn remember!
  "Returns `evaluation` with an :id."
  [results {:keys [path result-line] :as evaluation}]
  (let [number (:requests-made (swap! results update :requests-made inc))
        id (str "editor-" number)]
    (swap! results #(-> %
                        (assoc-in [:pending id] {:path path :line result-line})
                        (assoc-in [:results path result-line] {:id id :status :pending})))
    (show-file! results path)
    (assoc evaluation :id id)))

(defn note-reply!
  "`reply` is a message on its way to the view."
  [results {message-type :type :keys [id status] :as reply}]
  (when (= :host/repl-output message-type)
    (when-let [{:keys [path line]} (get-in @results [:pending id])]
      (let [words (set status)]
        (swap! results (fn [current]
                         (cond-> current
                           (= id (get-in current [:results path line :id]))
                           (update-in [:results path line] repl-state/answered-result reply words)
                           (contains? words "done") (update :pending dissoc id))))
        (show-file! results path)))))

(defn activate! [results]
  [(documents/on-document-change! (fn [document text-changed?]
                                    (let [file-path (documents/document-path document)]
                                      (when (and text-changed? (seq (get-in @results [:results file-path])))
                                        (swap! results update :results dissoc file-path)
                                        (show-file! results file-path)))))
   (editors/on-visible-editors-change! (fn []
                                         (doseq [file-path (keys (:results @results))]
                                           (show-file! results file-path))))
   (editors/on-active-editor-change! #(tell-keybindings! results))
   (api/disposable (fn []
                     (api/dispose! (vals (:decorations @results)))))])
