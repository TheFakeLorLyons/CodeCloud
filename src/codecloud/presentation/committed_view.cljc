(ns codecloud.presentation.committed-view
  "Ctrl+Shift, or Cmd+Shift on macOS, over a changed page shows it as last
  committed while the Changes layer is on. D with them keeps the last
  commit's code beside the page's own, or in an earlier commit, the code
  now beside the page as it was."
  (:require [codecloud.model.source :as source]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.handling :refer [changed quietly unchanged with-notice]]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.switches :as switches]))

(defn- view [{:keys [committed-hides-new?]}]
  (if committed-hides-new? :committed :committed-and-new))

(defn- changed-files [state namespace-id]
  (filter :base-text (get-in state [:snapshot :namespaces namespace-id :files])))

(defn- current-text
  "The open buffer's, else the source text, or nil before it arrives."
  [state namespace-id path]
  (or (get-in state [:buffers path :lines])
      (some (fn [file] (when (= path (:path file)) (:text file)))
            (file-texts/source-of state namespace-id))))

(defn- current-lines [state namespace-id path]
  (let [text (current-text state namespace-id path)]
    (if (string? text) (source/split-lines text) text)))

(defn- shows-changes?
  "Not the page being edited, whose caret needs its text."
  [{:keys [active-layers display-mode editing] :as state} namespace-id]
  (and (contains? active-layers :changes)
       (= :code display-mode)
       (not= namespace-id (:namespace-id editing))
       (seq (changed-files state namespace-id))))

(defn offered? [state namespace-id]
  (boolean (and (shows-changes? state namespace-id)
                (every? #(current-text state namespace-id (:path %)) (changed-files state namespace-id)))))

(defn wanted-page
  "Off any page the one shown stays, since a page that shrank can leave the
  pointer beside it. A page side by side shows its committed text already."
  [{:keys [side-by-side] :as state} pointed-id keys-held?]
  (cond
    (not keys-held?) nil
    (nil? pointed-id) (get-in state [:committed-view :namespace-id])
    (contains? side-by-side pointed-id) nil
    (offered? state pointed-id) pointed-id))

(defn- committed-measures
  "{path measures}, for sizing the page."
  [state namespace-id shown-view]
  (into {}
        (map (fn [{:keys [path base-text]}]
               [path (line-marks/measures (source/split-lines base-text)
                                          (current-lines state namespace-id path)
                                          shown-view)]))
        (changed-files state namespace-id)))

(defn showing
  "Sets :committed-view to {:namespace-id :view :files}, or to nil when the
  page isn't offered."
  [state namespace-id]
  (assoc state :committed-view
         (when (and namespace-id (offered? state namespace-id))
           (let [shown-view (view state)]
             {:namespace-id namespace-id
              :view shown-view
              :files (committed-measures state namespace-id shown-view)}))))

(defn- toggle-hides-new [state]
  (let [{toggled :state effects :effects} (switches/toggle state :committed-hides-new?)]
    {:state (if-let [namespace-id (get-in toggled [:committed-view :namespace-id])]
              (showing toggled namespace-id)
              toggled)
     :effects effects}))

;; Side by side

(defn- last-commit-and-now [{:keys [buffers] :as state} namespace-id]
  (when (shows-changes? state namespace-id)
    (for [{:keys [path language content-key base-key base-text]} (get-in state [:snapshot :namespaces namespace-id :files])
          :let [text (current-text state namespace-id path)]]
      {:path path :language language :old (or base-text text) :new text
       :text-keys [content-key base-key (get-in buffers [path :lines])]})))

(defn- paired-files
  "[[then now]] by path, nil for a file one lacks. A page's only file is
  paired with itself wherever it stood."
  [files-then files-now]
  (if (= 1 (count files-then) (count files-now))
    [[(first files-then) (first files-now)]]
    (let [[by-path-then by-path-now] (map #(into {} (map (juxt :path identity)) %) [files-then files-now])]
      (map (juxt by-path-then by-path-now) (distinct (map :path (concat files-then files-now)))))))

(defn- then-and-now
  "nil when the page of an earlier commit is the same now, or gone."
  [{:keys [snapshot working-snapshot buffers display-mode] :as state} namespace-id]
  (let [[files-then files-now] (map #(get-in % [:namespaces namespace-id :files]) [snapshot working-snapshot])
        text-in (fn [from-snapshot {:keys [path] :as file}]
                  (if file
                    (some #(when (= path (:path %)) (:text %)) (file-texts/source-of state namespace-id from-snapshot))
                    ""))]
    (when (and (= :code display-mode) files-now (not= (map :content-key files-then) (map :content-key files-now)))
      (for [[file-then file-now] (paired-files files-then files-now)
            :let [{:keys [path language]} (or file-then file-now)
                  unsaved-lines (get-in buffers [(:path file-now) :lines])]]
        {:path path :language language
         :old (text-in snapshot file-then)
         :new (or unsaved-lines (text-in working-snapshot file-now))
         :text-keys [(:content-key file-then) (:content-key file-now) unsaved-lines]}))))

(defn both-versions
  "Every file of the page, as side-by-side/page takes them, a text nil until
  it arrives. Empty when there is nothing to compare."
  [state namespace-id]
  (vec ((if (shown/history? state) then-and-now last-commit-and-now) state namespace-id)))

(defn pointed-page
  "The page under the pointer that the keys act on, a changed one or any of
  an earlier commit, or nil."
  [{:keys [committed-view hovered-id display-mode] :as state}]
  (let [pointed-id (or (:namespace-id committed-view) hovered-id)]
    (when (and pointed-id
               (if (shown/history? state) (= :code display-mode) (offered? state pointed-id)))
      pointed-id)))

(defn request-text-now
  "[state effect], for pages of an earlier commit side by side."
  [{:keys [side-by-side working-snapshot] :as state} namespace-ids]
  (if (shown/history? state)
    (shown/request-sources state (filter #(contains? side-by-side %) namespace-ids) working-snapshot)
    [state nil]))

(defn- toggle-side-by-side
  "`pointed-line` is {:path :line}, what to keep in view, or nil."
  [{:keys [side-by-side working-snapshot] :as state} pointed-line]
  (let [namespace-id (pointed-page state)]
    (cond
      (nil? namespace-id) (unchanged state)

      (empty? (both-versions state namespace-id))
      (unchanged (with-notice state (if (contains? (:namespaces working-snapshot) namespace-id)
                                      "This page is the same now."
                                      "This page is no longer in the code.")))

      :else
      (let [[state source-effect] (request-text-now
                                   (assoc state
                                          :side-by-side ((if (contains? side-by-side namespace-id) disj conj) side-by-side namespace-id)
                                          :committed-view nil)
                                   [namespace-id])]
        (changed state source-effect [:keep-in-view (assoc pointed-line :namespace-id namespace-id)])))))

(defn compared
  "{id {:own-side :versions :text-here?}} for the pages side by side.
  `:versions` changes with their text, and :own-side is the version the
  page itself is, :old in an earlier commit. nil when there are none."
  [{:keys [side-by-side] :as state}]
  (when (seq side-by-side)
    (into {}
          (keep (fn [namespace-id]
                  (when-let [files (seq (both-versions state namespace-id))]
                    [namespace-id {:own-side (if (shown/history? state) :old :new)
                                   :versions (mapv :text-keys files)
                                   :text-here? (every? #(and (:old %) (:new %)) files)}])))
          side-by-side)))

(def handlers
  {:show-committed (quietly showing)
   :toggle-side-by-side toggle-side-by-side
   :toggle-committed-hides-new toggle-hides-new})
