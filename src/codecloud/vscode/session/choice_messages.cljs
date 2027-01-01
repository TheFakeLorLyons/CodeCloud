(ns codecloud.vscode.session.choice-messages
  "What is picked and said on a tour's cards and typed on its slides: the
  changes made, taking them back, saving them on leaving the slide, and the
  answers file. While a tour is given, [:tour] in a session's state holds
  its :path and :cards, the :mistakes its file has, the :answers, the
  :problems the answers file tells of, where the changes :made since it
  was opened are, as {title spots}, and the files :to-save. All of it is
  touched in turn, as the documents are."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.change :as change]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.slide-code :as slide-code]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agent-edits :as agent-edits]
            [codecloud.vscode.api.documents :as documents]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.editing-messages :as editing-messages]))

;; Files

(defn open-files!
  "A task of {path document}, without files that aren't text in the cloud's
  folder."
  [{:keys [root-directory]} paths]
  (task/then (task/all (for [path (set paths)
                             :let [file-path (files/absolute-path root-directory path)]
                             :when (files/path-within root-directory file-path)]
                         (-> (documents/open-document file-path)
                             (task/then (fn [document] [path document]))
                             (task/recover (fn [_error] nil)))))
             #(into {} %)))

(defn- text-of [document]
  (source/normalize-text (documents/document-text document)))

(defn- saving-later!
  "A task of whether `make!`'s edits of the opened files were made. Files
  without unsaved changes until now are saved on leaving the slide."
  [{:keys [state]} opened make!]
  (let [clean-paths (into [] (comp (remove #(documents/document-dirty? (val %))) (map key)) opened)]
    (task/then (make!)
               (fn [made?]
                 (when made?
                   (swap! state update-in [:tour :to-save] (fnil into #{}) clean-paths))
                 made?))))

(defn- make-edits!
  "A task of whether all were made."
  [session opened edits]
  (let [texts (update-vals opened text-of)
        span-of (fn [{:keys [file start from]}]
                  (into (source/position-at (get texts file) start) (source/position-at (get texts file) (+ start (count from)))))]
    (if (empty? edits)
      (task/resolved true)
      (saving-later! session (select-keys opened (map :file edits))
                     #(editing-messages/replace-ranges! session (for [{:keys [file to] :as edit} edits]
                                                                  [file (get opened file) (span-of edit) to]))))))

;; Answers

(defn read-answers!
  "A task of the {:answers :acted-at} kept beside the tour."
  [{:keys [root-directory]} tour-path]
  (task/then (files/read-text (files/absolute-path root-directory (tour/answers-path tour-path)))
             (fn [text] {:answers (tour/read-answers text) :acted-at (tour/acted-at text)})))

(defn- note-act!
  "Before the answers are written, for something the person did. An agent
  that waits wakes for it, but not for what it did itself."
  [{:keys [state]}]
  (swap! state assoc-in [:tour :acted-at] (.toISOString (js/Date.))))

(defn find-problems!
  "A task of what is wrong with the tour, for whoever writes it: the
  mistakes in its file, or else the cards that don't fit the code. What was
  known, until the code has been read."
  [{:keys [state] :as session}]
  (let [{:keys [working-snapshot] {:keys [cards mistakes problems] :as given} :tour} @state
        paths (tour/files-named cards)]
    (cond
      (seq mistakes) (task/resolved mistakes)
      (nil? working-snapshot) (task/resolved problems)
      :else (task/then (task/all (map (common/text-reader session) paths))
                       (fn [texts]
                         (let [slide-state (slide-code/state-of working-snapshot (into {} (filter val) (zipmap paths texts)) given)]
                           (for [card cards
                                 message (slide-code/misfits slide-state card)]
                             {:card (:title card) :message message})))))))

(defn write-answers!
  "With the `problems` that `find-problems!` found, or finds now."
  ([session] (task/then (find-problems! session) #(write-answers! session %)))
  ([{:keys [host root-directory state] :as session} problems]
   (let [{:keys [path acted-at] :as given} (:tour (swap! state assoc-in [:tour :problems] (vec problems)))
         file-path (files/absolute-path root-directory (tour/answers-path path))
         text (tour/answers-text path given acted-at)]
     (task/recover (agent-edits/write-text! host file-path text)
                   (fn [error]
                     (common/post-notice! session (str "CodeCloud could not write your answer: " (task/error-text error))))))))

(defn- file-message
  "The file's text, or only that the view has it already, from `typing`,
  as :view/pick has it."
  [{:keys [state] :as session} path document {:keys [revision epoch text] :as typing}]
  (if (and (= path (:path typing))
           (= epoch (get-in @state [:edits path :epoch] 0))
           (= (editing-state/text-lines text) (editing-state/text-lines (text-of document))))
    (editing-messages/edited-message path revision document)
    (editing-messages/document-message session path document)))

(defn- post-answers! [{:keys [state] :as session}]
  (when-let [given (:tour @state)]
    (common/post! session (protocol/message :host/answers (select-keys given [:path :answers :made])))))

(defn- tell!
  "Sends the text of the files at `paths`, and how the cards stand now."
  [session paths typing]
  (task/then (open-files! session paths)
             (fn [opened]
               (doseq [[path document] opened]
                 (common/post! session (file-message session path document typing)))
               (post-answers! session)
               (write-answers! session))))

(defn- forget-picks! [{:keys [state]} titles]
  (swap! state update :tour tour/without-picks titles))

(defmethod common/handle-message :view/say [{:keys [state] :as session} {:keys [title text after]}]
  (common/in-turn! session (fn []
                             (swap! state update :tour tour/with-said title text after)
                             (note-act! session)
                             (post-answers! session)
                             (write-answers! session))))

;; Picking

(defn- card-called [{:keys [state]} title]
  (tour/card-called (get-in @state [:tour :cards]) title))

(defn- decided
  "What was picked on the card, as tour/decision has it."
  [{:keys [state] :as session} title]
  (tour/decision (card-called session title) (get-in @state [:tour :answers title :picked])))

(defn- edit-for-card!
  "Makes the :edits that `edits-for` gives for the texts of the change's
  files. Then the tour is as `after` has it, a function of the tour and of
  what gave the edits. A task of why not, or nil."
  [{:keys [state] :as session} change edits-for after]
  (task/then (open-files! session (map :file change))
             (fn [opened]
               (let [{:keys [edits problem] :as brought} (edits-for (update-vals opened text-of))]
                 (or problem
                     (task/then (make-edits! session opened edits)
                                (fn [made?]
                                  (if made?
                                    (do (swap! state update :tour after brought) nil)
                                    "VS Code did not change the files."))))))))

(defn- pick-on-card!
  "Only the person answers for a change that was in the files already."
  [session title picked by-agent?]
  (let [card (card-called session title)]
    (when-not (decided session title)
      (edit-for-card! session (:change (tour/decision card picked)) (partial tour/picking card picked)
                      (fn [given {:keys [was-made?] :as brought}]
                        (cond-> given (not (and by-agent? was-made?)) (tour/with-pick title picked brought)))))))

(defn- undo-on-card! [{:keys [state] :as session} title]
  (edit-for-card! session (:change (decided session title)) (partial tour/undoing (:tour @state) (card-called session title))
                  (fn [given _brought] (tour/without-picks given [title]))))

(defn- on-each-card!
  "Runs `action!` on one card after the other, and says what went wrong."
  [session titles typing action!]
  (let [cards (keep #(card-called session %) titles)]
    (-> (reduce (fn [earlier {:keys [title]}]
                  (task/then earlier (fn [problems]
                                       (task/then (task/resolved (action! title))
                                                  #(cond-> problems % (conj %))))))
                (task/resolved [])
                cards)
        (task/then (fn [problems]
                     (when (seq problems)
                       (common/post-notice! session (if (next cards)
                                                      (str (count problems) " of " (count cards) " cards couldn't be done. " (first problems))
                                                      (first problems))))
                     (editing-messages/analyze-soon! session)
                     (tell! session (tour/files-named (map #(dissoc % :code) cards)) typing))))))

(defn- tell-made!
  "What the agent changed by itself, whose slides may be out of sight."
  [session titles]
  (when-let [made (seq (filter #(decided session %) titles))]
    (common/post-notice! session (str "The agent made a change: “" (string/join "”, “" made) "”. You can undo it on its slide."))))

(defmethod common/handle-message :view/pick [session {:keys [titles picked typing by-agent?]}]
  (common/in-turn! session (fn []
                             (when-not by-agent? (note-act! session))
                             (task/then (on-each-card! session titles typing #(pick-on-card! session % picked by-agent?))
                                        (fn [_] (when by-agent? (tell-made! session titles)))))))

(defmethod common/handle-message :view/undo-picks [session {:keys [titles]}]
  (common/in-turn! session (fn []
                             (note-act! session)
                             (on-each-card! session titles nil #(undo-on-card! session %)))))

;; Typing

(defn- post-answers-soon!
  "The view passes over answers that come while it types."
  [session]
  (let [rest-milliseconds 300]
    (common/soon-in-turn! session :answers rest-milliseconds #(task/resolved (post-answers! session)))))

(defn- type-on-slide!
  "What is typed in a change becomes part of it."
  [{:keys [state] :as session} {:keys [path text replaced] [line column] :range :as edit}]
  (task/then (open-files! session [path])
             (fn [opened]
               (let [text-before (some-> (get opened path) text-of)
                     answers-before (get-in @state [:tour :answers])]
                 (task/then (saving-later! session opened #(editing-messages/apply-edit! session edit))
                            (fn [made?]
                              (when made?
                                (swap! state update :tour tour/with-typing text-before
                                       {:file path :start (source/offset-of text-before [line column]) :from replaced :to text})
                                (when (not= answers-before (get-in @state [:tour :answers]))
                                  (note-act! session)
                                  (write-answers! session)))
                              (post-answers-soon! session)))))))

(defmethod common/handle-message :view/edit [{:keys [state] :as session} edit]
  (common/in-turn! session #(if (:tour @state)
                              (type-on-slide! session edit)
                              (editing-messages/apply-edit! session edit))))

;; Leaving a slide

(defn- forget-undone!
  "A card is open again once its change has been taken back in an editor,
  by the person with Ctrl+Z or by an agent."
  [{:keys [state] :as session}]
  (let [{:keys [made undid?]} (:tour @state)
        made (filter (comp seq val) made)]
    (swap! state update :tour dissoc :undid?)
    (task/then (open-files! session (map :file (mapcat val made)))
               (fn [opened]
                 (let [texts (update-vals opened text-of)
                       undone (into [] (comp (filter (fn [[_ spots]] (change/undone? texts spots))) (map key)) made)]
                   (when (seq undone)
                     (forget-picks! session undone)
                     (when undid? (note-act! session))
                     (tell! session [] nil)))))))

(defn notice-undo!
  "After a change to a document, `undid?` when the person took one back."
  [{:keys [state] :as session} undid?]
  (let [settle-milliseconds 300]
    (when (seq (get-in @state [:tour :made]))
      (when undid? (swap! state assoc-in [:tour :undid?] true))
      (common/soon-in-turn! session :undone settle-milliseconds #(forget-undone! session)))))

(defn leave-slide!
  "Saves what the slide changed. A file that had unsaved changes before it
  stays unsaved."
  [{:keys [state] :as session}]
  (let [to-save (get-in @state [:tour :to-save])]
    (swap! state update :tour dissoc :to-save)
    (-> (forget-undone! session)
        (task/then (fn [_] (open-files! session to-save)))
        (task/then (fn [opened]
                     (task/all (map #(editing-messages/save-file! session %) (keys opened))))))))

(defmethod common/handle-message :view/leave-slide [session _message]
  (common/in-turn! session #(leave-slide! session)))
