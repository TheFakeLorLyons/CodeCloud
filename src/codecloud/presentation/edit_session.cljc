(ns codecloud.presentation.edit-session
  "Editing a page's file from the cloud, from beginning an edit to its
  end, with each change sent to the host, formatting, find and replace,
  and the inline results an edit to their line drops."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.find-state :as find-state]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.shown :as shown]))

;; Inline results

(defn- without-results-on [state path]
  (update state :inline-results #(into {} (remove (fn [[[result-path] _result]] (= path result-path))) %)))

(defn results-still-matching
  "The state keeping the inline results on the file at `path` only where
  their line still reads as it did, now that the file holds `lines`."
  [state path lines]
  (update state :inline-results
          #(into {}
                 (remove (fn [[[result-path line] {:keys [line-text]}]]
                           (and (= path result-path) (not= line-text (get lines line)))))
                 %)))

(defn without-results [state]
  (when (or (seq (:inline-results state)) (seq (:notices state)))
    (assoc state :inline-results {} :notices [])))

;; The edit

(defn editable?
  "True while the working tree shows and the file at `path` on page `node`
  is of a kind the cloud edits."
  [state node path]
  (and (= :working-tree (get-in state [:snapshot :id]))
       (catalog/editable? (page/file-language node path))))

(defn- comment-marker
  "What comments out a line of the file at `path` in `language-id`, or nil
  for files whose comments only enclose text, as HTML's and plain CSS's
  do."
  [path language-id]
  (when-not (= "css" (source/file-extension path))
    (:line-comment (catalog/language language-id))))

(defn- new-buffer [namespace-id path language text epoch]
  (let [opened (editing-state/buffer text)]
    (assoc opened
           :namespace-id namespace-id
           :path path
           :language language
           :unit (editing-state/indent-unit (:lines opened) language)
           :revision 0
           :acked 0
           :acked-key nil
           :epoch epoch)))

(defn- with-dirty [state path dirty?]
  (update state :dirty-paths (if dirty? conj disj) path))

(defn begin-editing
  "Puts the caret at `position` in the file at `path` on a page, opening a
  buffer for it, or explains why the file cannot be edited."
  [state {:keys [namespace-id path position select columns rows]}]
  (let [node (get-in state [:snapshot :namespaces namespace-id])
        language (page/file-language node path)
        existing (get-in state [:buffers path])
        source-file (some #(when (= path (:path %)) %) (shown/source-of state namespace-id))]
    (cond
      (not= :working-tree (get-in state [:snapshot :id]))
      (unchanged (with-notice state "History is read-only. Return to Now to edit."))

      (not (catalog/editable? language))
      (unchanged (with-notice state (str (:label (catalog/language language)) " is read-only until CodeCloud reads it.")))

      (and (nil? existing) (nil? source-file))
      (unchanged state)

      :else
      (let [opened (or existing (new-buffer namespace-id path language (:text source-file)
                                            (get-in state [:document-epochs path] 0)))
            placed (case select
                     :word (let [[from to] (editing-state/word-range opened position language)]
                             (editing-state/select-range opened from to))
                     :line (let [[from to] (editing-state/line-range opened position)]
                             (editing-state/select-range opened from to))
                     (editing-state/place opened position false))]
        (unchanged (-> (if (= path (get-in state [:editing :path])) state (shown/stop-editing state))
                       (assoc-in [:buffers path] placed)
                       (assoc :editing {:namespace-id namespace-id :path path :columns columns :rows rows}
                              :menu nil)
                       (repl-state/follow-page namespace-id)))))))

(defn- edited
  "The state after `edit` changed the buffer being edited. A change to
  the text goes to the host and clears the file's inline results."
  [state edit]
  (let [path (get-in state [:editing :path])
        before (get-in state [:buffers path])
        after (edit before)
        change (when-not (identical? (:lines before) (:lines after))
                 (editing-state/change-between (:lines before) (:lines after)))]
    (if change
      (let [revision (inc (:revision before))]
        (changed (-> state
                     (assoc-in [:buffers path] (assoc after :revision revision))
                     (with-dirty path true)
                     (without-results-on path))
                 (send-effect :view/edit (assoc change :path path :revision revision :epoch (:epoch before)))))
      (unchanged (assoc-in state [:buffers path] after)))))

(defn- edit
  "Applies an editing `command` to the buffer being edited."
  [state command & arguments]
  (let [{:keys [path rows]} (:editing state)
        {:keys [language unit]} (get-in state [:buffers path])
        options {:language language :tab-size page/tab-size :page-lines (max 1 (or rows 1))}
        [first-argument second-argument] arguments]
    (if (get-in state [:buffers path])
      (edited state
              (case command
                :type #(cond
                         (string/includes? first-argument "\n") (editing-state/insert % first-argument :paste)
                         (false? (get-in state [:settings :pairs-brackets?])) (editing-state/insert % first-argument :typing)
                         :else (editing-state/type-text % first-argument language))
                :paste #(editing-state/insert % first-argument :paste)
                :cut #(editing-state/insert % "" :cut)
                :move #(editing-state/move % first-argument second-argument options)
                :delete #(editing-state/delete % first-argument options)
                :break-line #(editing-state/break-line % language unit)
                :indent #(editing-state/indent % unit page/tab-size)
                :outdent #(editing-state/outdent % unit)
                :comment #(if-let [marker (comment-marker path language)] (editing-state/toggle-comment % marker) %)
                :undo editing-state/undo
                :redo editing-state/redo
                :select-all editing-state/select-all
                :place #(editing-state/place % first-argument second-argument)
                :select #(editing-state/select-range % first-argument second-argument)
                :select-word #(let [[from to] (editing-state/word-range % first-argument language)]
                                (editing-state/select-range % from to))
                :select-line #(let [[from to] (editing-state/line-range % first-argument)]
                                (editing-state/select-range % from to))))
      (unchanged state))))

(defn- acknowledge-edit [state {:keys [path revision content-key dirty?]}]
  (shown/settle-buffers (cond-> (with-dirty state path dirty?)
                          (get-in state [:buffers path])
                          (update-in [:buffers path] assoc :acked revision :acked-key content-key))))

(defn- take-document
  "Keeps the epoch even with no buffer open for `path`, since the host
  drops edits built on an older one."
  [state {:keys [path text content-key epoch dirty?]}]
  (shown/settle-buffers
   (cond-> (-> state
                     (assoc-in [:document-epochs path] epoch)
                     (with-dirty path dirty?)
                     (results-still-matching path (editing-state/text-lines text)))
           (get-in state [:buffers path])
           (update-in [:buffers path] (fn [current]
                                        (assoc (editing-state/rebase current text)
                                               :epoch epoch
                                               :acked (:revision current)
                                               :acked-key content-key))))))

(defn- request-format
  "Asks the host to format the file being edited with the editor's
  formatter, the top-level forms at the caret for :form and the whole
  file for :file."
  [state scope]
  (let [path (get-in state [:editing :path])
        {:keys [lines language revision epoch] :as buffer} (get-in state [:buffers path])]
    (if buffer
      (let [[start-line end-line] (when (= :form scope) (editing-state/format-range buffer))]
        (changed state (send-effect :view/format (cond-> {:path path :language language :revision revision :epoch epoch
                                                         :text (string/join "\n" lines)}
                                                  start-line (assoc :start-line start-line :end-line end-line)))))
      (unchanged state))))

(defn- tab
  "Formats the top-level form at the caret of code written as lists when
  Tab is pressed while editing, as Calva does in Clojure, and otherwise
  indents the selected lines, or the caret's."
  [state]
  (let [{:keys [language] :as buffer} (get-in state [:buffers (get-in state [:editing :path])])]
    (if (and buffer (:lisp? (catalog/language language)) (not (editing-state/selected? buffer)))
      (request-format state :form)
      (edit state :indent))))

(defn- take-formatted
  "The state after the host formatted the text of `path`, the buffer
  taking the formatted text as one change undo takes back, unless it
  changed after the text was sent."
  [state {:keys [path revision epoch text]}]
  (let [buffer (get-in state [:buffers path])]
    (if (and buffer text (= path (get-in state [:editing :path]))
             (= revision (:revision buffer)) (= epoch (:epoch buffer)))
      (edited state #(editing-state/reformatted % (editing-state/text-lines text) (:language %)))
      (unchanged state))))

;; Finding in the file being edited

(defn- edited-buffer
  [state]
  (get-in state [:buffers (get-in state [:editing :path])]))

(defn- found-matches
  [state]
  (let [{:keys [lines language]} (edited-buffer state)]
    (find-state/matches lines (:find state) language)))

(defn- reveal-caret
  "An effect bringing the caret of the file being edited into view."
  [state]
  (let [{:keys [namespace-id path]} (:editing state)
        [line column] (:caret (edited-buffer state))]
    [:reveal-line {:namespace-id namespace-id :path path :line (inc line) :column column}]))

(defn- selecting
  "The outcome of selecting `match` in the file being edited and bringing
  it into view, after `effects`, or of `state` and `effects` as they are
  without a match."
  [state match & effects]
  (if-let [{:keys [from to]} match]
    (let [selected (update-in state [:buffers (get-in state [:editing :path])] editing-state/select-range from to)]
      (apply changed selected (concat effects [(reveal-caret selected)])))
    (apply changed state effects)))

(defn- seed
  "What a find opening over `buffer` searches for, as {:text :from}, the
  search beginning at :from: the selected text on one line from where it
  begins, or the word at the caret from where the word begins, or nil."
  [{:keys [lines language] :as buffer}]
  (let [[[start-line start-column :as start] [end-line end-column]] (editing-state/ordered buffer)
        line-text (nth lines start-line)]
    (cond
      (and (editing-state/selected? buffer) (= start-line end-line))
      {:text (subs line-text start-column end-column) :from start}

      (editing-state/selected? buffer) nil

      :else
      (let [[[_ from :as word-start] [_ to]] (editing-state/word-range buffer start language)
            word (subs line-text from to)]
        (when (and (seq word) (editing-state/word-character? (subs word 0 1) language))
          {:text word :from word-start})))))

(defn- open-find
  "Opens the find over the edited file, seeded with the selection or the
  word at the caret, selecting the next match; an open find keeps its query.
  With no file edited, a notice says how to begin."
  [state {:keys [replace?]}]
  (if-let [buffer (edited-buffer state)]
    (let [{:keys [open?] :as find-session} (:find state)
          keeps-query? (and open? (find-state/current-index (found-matches state) buffer))
          {seed-text :text from :from} (when-not keeps-query? (seed buffer))
          opened (assoc state :find (cond-> (assoc find-session :open? true :replace? (boolean (or replace? (and open? (:replace? find-session)))))
                                      seed-text (assoc :query (if (:regex? find-session) (find-state/escaped seed-text) seed-text))))
          focus (if (and replace? (seq (get-in opened [:find :query]))) :replacement :query)
          start (or from (first (editing-state/ordered buffer)))]
      (selecting opened (find-state/following (found-matches opened) start) [:focus-find focus]))
    (unchanged (with-notice state "Click into a page's code to find in its file."))))

(defn- refound
  "The outcome of changing the find with `change`, the selection moving
  to the first match from where it begins, as the query grows letter by
  letter."
  [state change]
  (let [changed-find (update state :find change)]
    (if-let [buffer (edited-buffer changed-find)]
      (let [[start] (editing-state/ordered buffer)]
        (selecting changed-find (find-state/following (found-matches changed-find) start)))
      (unchanged changed-find))))

(defn- find-step
  "Selects the next or previous match, `direction` :next or :previous."
  [state direction]
  (if-let [buffer (edited-buffer state)]
    (selecting state (find-state/stepped (found-matches state) buffer direction))
    (unchanged state)))

(defn- replace-match
  "Replaces the current match and selects the next, or with no match
  selected, selects the next match first, as an editor's replace does."
  [state]
  (let [found (found-matches state)
        buffer (edited-buffer state)
        index (when buffer (find-state/current-index found buffer))]
    (if index
      (let [{replaced :state effects :effects} (edited state #(find-state/replaced-match % (:find state) (nth found index)))]
        (apply selecting replaced (find-state/following (found-matches replaced) (:caret (edited-buffer replaced))) effects))
      (find-step state :next))))

(defn- replace-all
  "Replaces every match in the file being edited as one change, which
  undo takes back whole."
  [state]
  (let [found (found-matches state)]
    (if (and (edited-buffer state) (seq found))
      (edited state #(find-state/replaced-all % (:find state) found))
      (unchanged state))))

(defn close-find
  "The outcome of closing the find, the keyboard going back to the page
  being edited."
  [state]
  (changed (assoc-in state [:find :open?] false) [:focus-editor]))

;; Handlers

(def ^:private find-handlers
  {:open-find open-find
   :close-find close-find
   :set-find-query (fn [state query] (refound state #(assoc % :query (str query))))
   :set-find-replacement (quietly (fn [state replacement] (assoc-in state [:find :replacement] (str replacement))))
   :toggle-find-option (fn [state option]
                         (if (contains? #{:case? :word? :regex?} option)
                           (refound state #(update % option not))
                           (unchanged state)))
   :toggle-find-replace (fn [state]
                          (let [shown (update-in state [:find :replace?] not)]
                            (changed shown [:focus-find (if (get-in shown [:find :replace?]) :replacement :query)])))
   :find-step find-step
   :replace-match replace-match
   :replace-all replace-all})

(def ^:private editing-handlers
  {:begin-editing begin-editing
   :edit edit
   :tab tab
   :format-code request-format
   ;; The first key of a chord, such as Ctrl+Alt+C, waiting for its second.
   :chord (fn [state first-key] (unchanged (assoc state :chord first-key)))
   ;; Escape closes the find, then takes away inline results and notices,
   ;; before it stops editing.
   :end-editing (fn [state]
                  (if (get-in state [:find :open?])
                    (close-find state)
                    (unchanged (or (without-results state) (shown/stop-editing state)))))
   :save-file (fn [state]
                (if-let [path (get-in state [:editing :path])]
                  (changed state (send-effect :view/save {:path path}))
                  (unchanged state)))})

(def handlers (merge editing-handlers find-handlers))

(def message-handlers
  {:host/edited (quietly acknowledge-edit)
   :host/document (quietly take-document)
   :host/dirty (quietly (fn [state {:keys [path dirty?]}] (with-dirty state path dirty?)))
   :host/formatted take-formatted})
