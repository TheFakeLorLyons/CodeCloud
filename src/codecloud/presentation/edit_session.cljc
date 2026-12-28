(ns codecloud.presentation.edit-session
  "Editing a file on its page or on a tour's slide: the caret, changes sent
  to the host, formatting, find and replace."
  (:require [clojure.string :as string]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.find-state :as find-state]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.proposal :as proposal]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.shown :as shown]))

;; Inline results

(defn- without-results-on [state path]
  (update state :inline-results #(into {} (remove (fn [[[result-path] _result]] (= path result-path))) %)))

(defn results-still-matching
  "Drops inline results whose line has changed."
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

(defn editable? [state node path]
  (and (= :working-tree (get-in state [:snapshot :id]))
       (catalog/editable? (page/file-language node path))))

(defn- comment-marker
  "nil when comments only enclose text, as in HTML and plain CSS."
  [path language-id]
  (when-not (= "css" (source/file-extension path))
    (:line-comment (catalog/language language-id))))

(defn- with-dirty [state path dirty?]
  (update state :dirty-paths (if dirty? conj disj) path))

(defn- refuse-in-history
  "Says why once, however often the code is clicked."
  [state]
  (let [notice "History is read-only. Return to Now to edit."]
    (unchanged (cond-> state (not= notice (peek (:notices state))) (with-notice notice)))))

(defn- placed
  "`select` is :word, :line, or nil."
  [{:keys [language] :as buffer} position select]
  (case select
    :word (let [[from to] (editing-state/word-range buffer position language)] (editing-state/select-range buffer from to))
    :line (let [[from to] (editing-state/line-range buffer position)] (editing-state/select-range buffer from to))
    (editing-state/place buffer position false)))

(defn begin-on-slide
  "`piece` is where on the slide, as kept-parts has it. With `proposed?` the
  place is in the text that the change there proposes. Any text can be typed
  in here, whether or not the cloud reads its language."
  [state {:keys [piece path proposed? position select]}]
  (let [{:keys [editing]} state
        here? (= [path (boolean proposed?)] [(:path editing) (boolean (:proposed? editing))])
        kept (kept-parts/keep-parts (cond-> state (not here?) shown/stop-editing))
        opened (cond
                 (not proposed?) (shown/open-buffer kept path)
                 here? (shown/edited-buffer kept)
                 :else (proposal/buffer kept piece path))]
    (unchanged (if opened
                 (-> kept
                     (assoc :editing (cond-> {:namespace-id (:namespace-id opened) :path path :piece piece}
                                       proposed? (assoc :proposed? true))
                            :menu nil)
                     (shown/with-edited-buffer (placed opened position select)))
                 state))))

(defn begin-editing [state {:keys [namespace-id path position select columns rows]}]
  (let [node (get-in state [:snapshot :namespaces namespace-id])
        language (page/file-language node path)
        existing (get-in state [:buffers path])
        source-file (some #(when (= path (:path %)) %) (file-texts/source-of state namespace-id))]
    (cond
      (not= :working-tree (get-in state [:snapshot :id]))
      (refuse-in-history state)

      (not (catalog/editable? language))
      (unchanged (with-notice state (str (:label (catalog/language language)) " is read-only until CodeCloud reads it.")))

      (and (nil? existing) (nil? source-file))
      (unchanged state)

      :else
      (let [opened (or existing (shown/new-buffer state path (:text source-file)))]
        (unchanged (-> (if (= path (get-in state [:editing :path])) state (shown/stop-editing state))
                       (assoc-in [:buffers path] (placed opened position select))
                       (assoc :editing {:namespace-id namespace-id :path path :columns columns :rows rows}
                              :menu nil)
                       (repl-state/follow-page namespace-id)))))))

(defn- in-file
  "`continue` takes the state with the caret in a file. When it is in what a
  slide proposes, the change is made first."
  [state continue]
  (if (get-in state [:editing :proposed?])
    (let [{made :state making :effects :as outcome} (proposal/make-change state (get-in state [:editing :path]))]
      (if (get-in made [:editing :proposed?])
        outcome
        (update (continue made) :effects #(into making %))))
    (continue state)))

(defn- typed-on-slide
  "What an edit, as editing-state/change-between has it, does to the
  changes on the tour's slides, before it is made."
  [{:keys [tour] :as state} path lines-before {[line column] :range :keys [text replaced]}]
  (if tour
    (let [text-before (str (string/join "\n" lines-before) "\n")
          edit {:file path :start (source/offset-of text-before [line column]) :from replaced :to text}]
      (update (proposal/take-up state edit text-before) :state update :tour tour/with-typing text-before edit))
    (unchanged state)))

(defn- edited
  "A change to the text goes to the host and clears the file's inline results."
  [state edit]
  (let [before (shown/edited-buffer state)
        after (edit before)]
    (if (identical? (:lines before) (:lines after))
      (unchanged (shown/with-edited-buffer state after))
      (in-file state
               (fn [{{:keys [path]} :editing :as state}]
                 (let [before (get-in state [:buffers path])
                       after (edit before)
                       change (editing-state/change-between (:lines before) (:lines after))
                       revision (inc (:revision before))]
                   (if change
                     (let [{:keys [state effects]} (typed-on-slide state path (:lines before) change)]
                       (apply changed
                              (-> state
                                  (assoc-in [:buffers path] (assoc after :revision revision))
                                  (with-dirty path true)
                                  (without-results-on path))
                              (conj effects (send-effect :view/edit (assoc change :path path :revision revision :epoch (:epoch before))))))
                     (unchanged (assoc-in state [:buffers path] after)))))))))

(defn- edit [state command & arguments]
  (let [{:keys [path rows piece]} (:editing state)
        {:keys [language unit] :as buffer} (shown/edited-buffer state)
        rows-of-slide 20
        options {:language language :tab-size page/tab-size :page-lines (max 1 (or rows rows-of-slide))}
        [first-argument second-argument] arguments]
    (if buffer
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
                :select-all (if-let [[from to] (when piece (kept-parts/part-selected-in state))]
                              #(editing-state/select-range % [(dec from) 0] [(dec to) (count (get-in % [:lines (dec to)]))])
                              editing-state/select-all)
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

(defn take-document
  "Keeps the epoch even without a buffer, since the host drops edits built
  on an older one."
  [state {:keys [path text content-key epoch dirty?]}]
  (let [current (or (get-in state [:buffers path])
                    ;; It stays until the cloud has read the file again.
                    (when (:tour state) (assoc (shown/new-buffer state path text) :revision 1)))]
    (shown/settle-buffers
     (cond-> (-> state
                 (assoc-in [:document-epochs path] epoch)
                 (with-dirty path dirty?)
                 (results-still-matching path (editing-state/text-lines text)))
       current
       (assoc-in [:buffers path] (assoc (editing-state/rebase current text)
                                        :epoch epoch
                                        :acked (:revision current)
                                        :acked-key content-key))))))

(defn without-files-outside
  "Forgets files that only a tour showed."
  [state]
  (update state :buffers #(into {} (filter (comp :namespace-id val)) %)))

(defn- request-format
  "`scope` is :form for the forms at the caret, or :file."
  [state scope]
  (if (shown/edited-buffer state)
    (in-file state
             (fn [{{:keys [path]} :editing :as state}]
               (let [{:keys [lines language revision epoch] :as buffer} (get-in state [:buffers path])
                     [start-line end-line] (when (= :form scope) (editing-state/format-range buffer))]
                 (changed state (send-effect :view/format (cond-> {:path path :language language :revision revision :epoch epoch
                                                                   :text (string/join "\n" lines)}
                                                            start-line (assoc :start-line start-line :end-line end-line)))))))
    (unchanged state)))

(defn- tab
  "Formats the form in Lisps, as Calva does, and indents elsewhere."
  [state]
  (let [{:keys [language] :as buffer} (shown/edited-buffer state)]
    (if (and buffer (:lisp? (catalog/language language)) (not (editing-state/selected? buffer)))
      (request-format state :form)
      (edit state :indent))))

(defn- take-formatted
  "One change to undo. Ignored when the text changed since it was sent."
  [state {:keys [path revision epoch text]}]
  (let [buffer (get-in state [:buffers path])]
    (if (and buffer text (= path (get-in state [:editing :path]))
             (= revision (:revision buffer)) (= epoch (:epoch buffer)))
      (edited state #(editing-state/reformatted % (editing-state/text-lines text) (:language %)))
      (unchanged state))))

;; Finding in the file being edited

(defn- found-matches
  [state]
  (let [{:keys [lines language]} (shown/edited-buffer state)]
    (find-state/matches lines (:find state) language)))

(defn- reveal-caret [state]
  (let [{:keys [namespace-id path]} (:editing state)
        [line column] (:caret (shown/edited-buffer state))]
    [:reveal-line {:namespace-id namespace-id :path path :line (inc line) :column column}]))

(defn- selecting [state match & effects]
  (if-let [{:keys [from to]} match]
    (let [selected (shown/with-edited-buffer state (editing-state/select-range (shown/edited-buffer state) from to))]
      (apply changed selected (concat effects [(reveal-caret selected)])))
    (apply changed state effects)))

(defn- seed
  "{:text :from} to search for: the selection, or the word at the caret."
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

(defn- open-find [state {:keys [replace?]}]
  (if-let [buffer (shown/edited-buffer state)]
    (let [{:keys [open?] :as find-session} (:find state)
          keeps-query? (and open? (find-state/current-index (found-matches state) buffer))
          {seed-text :text from :from} (when-not keeps-query? (seed buffer))
          opened (assoc state :find (cond-> (assoc find-session :open? true :replace? (boolean (or replace? (and open? (:replace? find-session)))))
                                      seed-text (assoc :query (if (:regex? find-session) (find-state/escaped seed-text) seed-text))))
          focus (if (and replace? (seq (get-in opened [:find :query]))) :replacement :query)
          start (or from (first (editing-state/ordered buffer)))]
      (selecting opened (find-state/following (found-matches opened) start) [:focus-find focus]))
    (if (shown/history? state)
      (refuse-in-history state)
      (unchanged (with-notice state "Click into a page's code to find in its file.")))))

(defn- refound [state change]
  (let [changed-find (update state :find change)]
    (if-let [buffer (shown/edited-buffer changed-find)]
      (let [[start] (editing-state/ordered buffer)]
        (selecting changed-find (find-state/following (found-matches changed-find) start)))
      (unchanged changed-find))))

(defn- find-step [state direction]
  (if-let [buffer (shown/edited-buffer state)]
    (selecting state (find-state/stepped (found-matches state) buffer direction))
    (unchanged state)))

(defn- replace-match
  "With no match selected, selects the next one first, as editors do."
  [state]
  (let [found (found-matches state)
        buffer (shown/edited-buffer state)
        index (when buffer (find-state/current-index found buffer))]
    (if index
      (let [{replaced :state effects :effects} (edited state #(find-state/replaced-match % (:find state) (nth found index)))]
        (apply selecting replaced (find-state/following (found-matches replaced) (:caret (shown/edited-buffer replaced))) effects))
      (find-step state :next))))

(defn- replace-all [state]
  (let [found (found-matches state)]
    (if (and (shown/edited-buffer state) (seq found))
      (edited state #(find-state/replaced-all % (:find state) found))
      (unchanged state))))

(defn close-find [state]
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
   :begin-on-slide begin-on-slide
   :edit edit
   :tab tab
   :format-code request-format
   ;; The first key of a chord such as Ctrl+Alt+C.
   :chord (fn [state first-key] (unchanged (assoc state :chord first-key)))
   ;; Escape closes the find, then clears results and notices, then stops
   ;; editing.
   :end-editing (fn [state]
                  (if (get-in state [:find :open?])
                    (close-find state)
                    (unchanged (or (without-results state) (shown/stop-editing state)))))
   :save-file (fn [{{:keys [path proposed?]} :editing :as state}]
                (if (and path (not proposed?))
                  (changed state (send-effect :view/save {:path path}))
                  (unchanged state)))})

(def handlers (merge editing-handlers find-handlers {:refuse-in-history refuse-in-history}))

(def message-handlers
  {:host/edited (quietly acknowledge-edit)
   :host/document (quietly take-document)
   :host/dirty (quietly (fn [state {:keys [path dirty?]}] (with-dirty state path dirty?)))
   :host/formatted take-formatted})
