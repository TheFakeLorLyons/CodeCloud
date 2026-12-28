(ns codecloud.vscode.session.tour-messages
  "The tours in a cloud's folder, and the one being given."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]
            [codecloud.model.uncommitted :as uncommitted]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.agent-edits :as agent-edits]
            [codecloud.vscode.api :as api]
            [codecloud.vscode.api.editors :as editors]
            [codecloud.vscode.api.folders :as folders]
            [codecloud.vscode.api.prompts :as prompts]
            [codecloud.vscode.clouds :as clouds]
            [codecloud.vscode.session.choice-messages :as choice-messages]
            [codecloud.vscode.session.common :as common]
            [codecloud.vscode.session.editing-messages :as editing-messages]))

(defn send-tours!
  "Once they are known, since the view forgets its place in tours that are
  gone."
  [{:keys [root-directory] {:keys [index]} :host :as session}]
  (clouds/after-first-search
   index
   #(common/post! session (protocol/message :host/tours {:paths (into []
                                                                      (keep (partial files/path-within root-directory))
                                                                      @(:tours index))}))))

(defn follow-tours!
  "Returns a disposable."
  [{:keys [host state] :as session}]
  (let [tours (get-in host [:index :tours])
        watch-key [state :tours]]
    (add-watch tours watch-key (fn [_key _reference _previous _current]
                                 (when (:ready? @state)
                                   (send-tours! session))))
    (api/disposable #(remove-watch tours watch-key))))

(defn- documents-outside!
  "A task of the text of the files the cards name and the cloud leaves out."
  [{:keys [state] :as session} cards]
  (let [in-the-cloud (into #{} (mapcat #(map :path (:files (val %)))) (get-in @state [:working-snapshot :namespaces]))]
    (task/then (choice-messages/open-files! session (remove in-the-cloud (tour/files-named cards)))
               #(mapv (fn [[path document]] (editing-messages/document-message session path document)) %))))

(defn- tell-writer!
  "Whoever changed the tour's file learns through the answers file what is
  wrong with it, and which picks are gone."
  [{:keys [state] :as session} {answers-before :answers problems-before :problems}]
  (task/then (choice-messages/find-problems! session)
             (fn [problems]
               (when (or (not= answers-before (get-in @state [:tour :answers]))
                         (not= (seq problems-before) (seq problems)))
                 (choice-messages/write-answers! session problems)))))

(defn- send-tour!
  "`changed?` when it was sent before. Opening a tour writes nothing."
  [{:keys [root-directory state] :as session} tour-path changed?]
  (task/then (files/read-text (files/absolute-path root-directory tour-path))
             (fn [text]
               (let [{given :tour :keys [problems] :as reading} (if text
                                                                  (tour/read-tour text)
                                                                  {:problems [{:line 1 :message "The file isn't there."}]})
                     [before _after] (swap-vals! state update :tour #(cond-> (assoc % :mistakes problems)
                                                                       given (tour/with-cards (:cards given))))]
                 (-> (documents-outside! session (:cards given))
                     (task/then (fn [documents]
                                  (common/post! session (protocol/message :host/tour
                                                                          (merge reading
                                                                                 (select-keys (:tour @state) [:path :answers :made :anew?])
                                                                                 {:documents documents})))))
                     (task/then (fn [_] (when changed? (tell-writer! session (:tour before))))))))))

(defn- end-tour!
  "Saves what its slide changed."
  [{:keys [state] :as session}]
  (api/dispose! [(get-in @state [:tour :watcher])])
  (task/then (choice-messages/leave-slide! session)
             (fn [_] (swap! state dissoc :tour))))

(defn close-tour! [session]
  (common/in-turn! session #(end-tour! session)))

(defn open-tour!
  "Gives the tour, and again whenever its file is saved. One written `anew?`
  begins at its start."
  [{:keys [root-directory state] :as session} tour-path & {:keys [anew?]}]
  (let [settle-milliseconds 100
        send-again! (fn [_]
                      (common/soon-in-turn! session :tour settle-milliseconds
                                            #(when (= tour-path (get-in @state [:tour :path]))
                                               (send-tour! session tour-path true))))]
    (common/in-turn! session
                     (fn []
                       (-> (end-tour! session)
                           (task/then (fn [_] (choice-messages/read-answers! session tour-path)))
                           (task/then (fn [answers]
                                        (swap! state assoc :tour {:path tour-path
                                                                  :answers answers
                                                                  :anew? anew?
                                                                  :watcher (folders/watch! root-directory tour-path send-again!)})
                                        (send-tour! session tour-path false))))))))

(defmethod common/handle-message :view/open-tour [session message]
  (open-tour! session (:path message)))

(defmethod common/handle-message :view/close-tour [session _message]
  (close-tour! session))

(defmethod common/handle-message :view/open-beside [{:keys [root-directory]} {:keys [path line]}]
  (editors/show-beside! (files/absolute-path root-directory path) line 1))

;; Making tours

(defn- write-tour!
  "A task, which fails when the file has unsaved changes. Nobody is invited
  to the tour."
  [{:keys [host root-directory]} tour-path text]
  (let [tour-file (files/absolute-path root-directory tour-path)]
    (if ((common/unsaved-text-finder root-directory) tour-path)
      (task/rejected (js/Error. (str tour-path " has unsaved changes. Save it first.")))
      (do
        ;; Known before the watchers hear of it.
        (swap! (:tours-made-here host) conj (clouds/comparison-path tour-file))
        (agent-edits/write-text! host tour-file text)))))

(defn- telling-failure [session making]
  (task/recover making (fn [error] (common/post-notice! session (str "CodeCloud could not make the tour: " (task/error-text error))))))

(defn- begin-tour!
  "Asks for a title and writes the tour that `text-for` gives for it, for
  the person to go on with."
  [{:keys [root-directory] :as session} text-for]
  (task/then (prompts/input-box {:title "New Tour"
                                 :prompt "What the tour is about"
                                 :placeholder "How saving works"
                                 :validate (fn [typed]
                                             (cond
                                               (string/blank? typed) "A tour needs a title."
                                               (files/path-exists? (files/absolute-path root-directory (tour/path-for-title typed)))
                                               (str (tour/path-for-title typed) " is there already.")))})
             (fn [title]
               (when title
                 (let [tour-path (tour/path-for-title title)]
                   (task/then (write-tour! session tour-path (text-for (string/trim title)))
                              (fn [_]
                                (open-tour! session tour-path)
                                (editors/show-beside! (files/absolute-path root-directory tour-path) 1 1))))))))

(defmethod common/handle-message :view/new-tour [session {:keys [path]}]
  (telling-failure session (begin-tour! session #(tour/starter % path))))

(defmethod common/handle-message :view/add-to-tour [{:keys [host root-directory] :as session} {:keys [card]}]
  (let [found (keep #(files/path-within root-directory %) @(get-in host [:index :tours]))
        add-to! (fn [tour-path]
                  (task/then (files/read-text (files/absolute-path root-directory tour-path))
                             (fn [text]
                               (let [{[{:keys [line message]}] :problems {:keys [cards]} :tour} (tour/read-tour (or text ""))
                                     {:keys [title] :as added} (update card :title #(tour/free-title cards %))
                                     text-after (when cards (tour-writing/with-cards (source/normalize-text text) [added] nil))]
                                 (if text-after
                                   (task/then (write-tour! session tour-path text-after)
                                              (fn [_] (editors/show-beside! (files/absolute-path root-directory tour-path)
                                                                            (tour-writing/line-of text-after title) 1)))
                                   (common/post-notice! session (str tour-path " has a mistake in line " line ". " message)))))))]
    (telling-failure session
                     (task/then (if (seq found)
                                  (prompts/choose "Add to a Tour" "The tour to add a slide to"
                                                  (conj (mapv (fn [path] {:label (tour/tour-name path) :description path :value path}) found)
                                                        {:label "A new tour…" :value :new}))
                                  (task/resolved :new))
                                (fn [chosen]
                                  (cond
                                    (= :new chosen) (begin-tour! session #(tour-writing/new-tour % [card]))
                                    chosen (add-to! chosen)))))))

(defn- write-review!
  "A task. What was picked, said, and answered on a card stays while its
  change does."
  [{:keys [host root-directory] :as session} {:keys [text cards earlier-cards]}]
  (let [answers-path (tour/answers-path uncommitted/tour-path)]
    (-> (write-tour! session uncommitted/tour-path text)
        (task/then (fn [_] (close-tour! session)))
        (task/then (fn [_] (choice-messages/read-answers! session uncommitted/tour-path)))
        (task/then (fn [answers]
                     (when-let [answers-text (tour/answers-text-after uncommitted/tour-path {:cards earlier-cards :answers answers}
                                                                      cards (.toISOString (js/Date.)))]
                       (agent-edits/write-text! host (files/absolute-path root-directory answers-path) answers-text)))))))

(defn review-changes!
  "Gives a tour of what changed since the last commit in the files and
  folders at `paths`, or in every file of the cloud without them."
  [session paths]
  (let [parallel-reads 16
        read-text (common/text-reader session)]
    (telling-failure
     session
     (task/then
      (common/once-read session :working-snapshot)
      (fn [snapshot]
        (let [files (uncommitted/changed-files snapshot paths)]
          (task/then
           (task/map-limited parallel-reads read-text (cons uncommitted/tour-path (map :path files)))
           (fn [[earlier-text & texts]]
             (if-let [review (uncommitted/review files (zipmap (map :path files) texts) earlier-text)]
               (task/then (write-review! session review)
                          (fn [_] (open-tour! session uncommitted/tour-path :anew? true)))
               (common/post-notice! session "Nothing has changed since the last commit."))))))))))

(defmethod common/handle-message :view/review-changes [session {:keys [paths]}]
  (review-changes! session paths))
