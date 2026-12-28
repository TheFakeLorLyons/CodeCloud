(ns codecloud.presentation.proposal
  "Typing in the lines a slide proposes. The caret stands in the text as it
  would be, [:tour :proposed], and nothing is changed by that. The first
  character typed makes the change, here at once and then in the editor, so
  typing never waits."
  (:require [clojure.string :as string]
            [codecloud.model.change :as change]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.handling :refer [changed send-effect unchanged with-notice]]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.shown :as shown]))

(defn- making
  "What codecloud.model.change/bring tells of making the change that shows."
  [state]
  (let [{:keys [change]} (choices/proposal state (choices/card state))]
    (change/bring (file-texts/texts-now state (map :file change)) change :new)))

(defn open?
  "The card shown proposes a change that nothing was picked for."
  [state]
  (= :open (:standing (choices/proposal state (choices/card state)))))

(defn buffer
  "The file at `path` as the change would leave it, or nil."
  [state piece path]
  (when-let [text (when (open? state) (get-in (making state) [:texts path]))]
    (assoc (shown/new-buffer state path text) :piece piece :parts (kept-parts/proposed-parts state piece))))

(defn- with-change
  "The file's buffer once the change is made there, as one step to undo."
  [state texts-before edits path text]
  (let [opened (shown/open-buffer state path)
        lines (editing-state/text-lines text)
        start (some #(when (= path (:file %)) (:start %)) edits)]
    (if start
      (let [place (source/position-at (get texts-before path) start)]
        (-> state
            (assoc-in [:buffers path] (-> (editing-state/place opened place false)
                                          (editing-state/rewritten lines place :change)
                                          (update :revision inc)))
            (update :dirty-paths conj path)))
      state)))

(defn make-change
  "Makes the change that shows, for typing in the file at `path`. The host
  makes it too, and where its text is then the same as here it takes what is
  typed next as it takes any edit. Leaves the caret where it was."
  [{:keys [tour] :as state} path]
  (let [{:keys [title] :as card} (choices/card state)
        {:keys [change]} (choices/proposal state card)
        texts-before (file-texts/texts-now state (map :file change))
        {:keys [texts edits problem] :as brought} (change/bring texts-before change :new)
        picked (if (string? (:trying tour)) (:trying tour) :modify)]
    (if problem
      (unchanged (with-notice state problem))
      (let [proposed (:proposed tour)
            made (reduce-kv #(with-change %1 texts-before edits %2 %3) (kept-parts/keep-parts state) texts)
            {:keys [revision epoch lines]} (shown/open-buffer made path)]
        (changed (cond-> (-> made
                             (update :tour dissoc :trying :proposed)
                             (update :editing dissoc :proposed?)
                             (update :tour tour/with-pick title picked brought)
                             (kept-parts/after-making (or proposed {:piece (kept-parts/piece-showing made path)})))
                   proposed (update-in [:buffers path] merge (select-keys proposed [:caret :anchor :goal])))
                 (send-effect :view/pick {:titles [title]
                                          :picked picked
                                          :typing {:path path :revision revision :epoch epoch :text (string/join "\n" lines)}}))))))

(defn take-up
  "Typing in an open change that is in the files already modifies it.
  `edit` is about to be made in `text`, its file's until now."
  [state {:keys [file] :as edit} text]
  (let [{:keys [was-made? spots]} (when (open? state) (making state))]
    (if (and was-made? (not= (map :now spots) (map :now (change/after-edit spots text edit))))
      (make-change state file)
      (unchanged state))))

(defn changed-place
  "{:path :position} where the words that the card's change put in the file
  begin to differ from the old ones, or nil when that isn't clear."
  [state]
  (let [{:keys [title] :as card} (choices/card state)
        {:keys [change]} (choices/proposal state card)
        texts (file-texts/texts-now state (map :file change))
        {:keys [file before now] :as spot} (first (or (get-in state [:tour :made title]) (:spots (change/bring texts change :new))))
        [start] (when spot (change/region (get texts file) spot true))
        ;; A change that was in the file already put nothing there itself.
        old-words (or (some #(when (= [file now] [(:file %) (:new %)]) (:old %)) change) before)]
    (when start
      {:path file
       :position (source/position-at (get texts file) (+ start (editing-state/common-prefix old-words now)))})))
