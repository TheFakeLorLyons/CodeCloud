(ns codecloud.presentation.committed-view
  "Holding Ctrl+Shift, or Cmd+Shift on macOS, over a changed page while the
  Changes layer is on shows the page as last committed: its removed lines
  back on red, its changed lines as they were, and its added lines hidden,
  or kept after the old ones when the viewer turns hiding them off. The
  page keeps its columns, growing or shrinking downward, and lets go when
  the keys come up."
  (:require [codecloud.model.source :as source]
            [codecloud.presentation.handling :refer [quietly remembered-toggle]]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.shown :as shown]))

(defn view
  "The view of line-marks/views a committed page shows, as the viewer
  chose."
  [{:keys [committed-hides-new?]}]
  (if committed-hides-new? :committed :committed-and-new))

(defn- changed-files
  "The files of page `namespace-id` that carry their text from the last
  commit, which only the working tree's changed files do."
  [state namespace-id]
  (filter :base-text (get-in state [:snapshot :namespaces namespace-id :files])))

(defn- current-text
  "The text the page shows of `path` now, its buffer's lines while one is
  open or else its source text, or nil while its text has not arrived."
  [state namespace-id path]
  (or (get-in state [:buffers path :lines])
      (some (fn [file] (when (= path (:path file)) (:text file)))
            (shown/source-of state namespace-id))))

(defn- current-lines [state namespace-id path]
  (let [text (current-text state namespace-id path)]
    (if (string? text) (source/split-lines text) text)))

(defn offered?
  "True when page `namespace-id` can show as committed: the Changes layer
  is on, the page shows code, a file of it changed and its text is here,
  and it is not the page being edited, whose caret keeps its text."
  [{:keys [active-layers display-mode editing] :as state} namespace-id]
  (let [changed (changed-files state namespace-id)]
    (boolean (and (contains? active-layers :changes)
                  (= :code display-mode)
                  (not= namespace-id (:namespace-id editing))
                  (seq changed)
                  (every? #(current-text state namespace-id (:path %)) changed)))))

(defn wanted-page
  "The page to show as committed, given the page under the pointer and
  whether the keys are held, or nil. Off any page, the page shown stays,
  since one that shrank to its committed text can leave the pointer
  beside it."
  [state pointed-id keys-held?]
  (cond
    (not keys-held?) nil
    (nil? pointed-id) (get-in state [:committed-view :namespace-id])
    (offered? state pointed-id) pointed-id))

(defn- committed-measures
  "{path measures} of each changed file of page `namespace-id` as `view`
  shows it, for sizing the page."
  [state namespace-id shown-view]
  (into {}
        (map (fn [{:keys [path base-text]}]
               [path (line-marks/measures (source/split-lines base-text)
                                          (current-lines state namespace-id path)
                                          shown-view)]))
        (changed-files state namespace-id)))

(defn showing
  "The state showing page `namespace-id` as committed in :committed-view,
  {:namespace-id :view :files}, the files' measures by path, or showing no
  page so when nil or not offered."
  [state namespace-id]
  (assoc state :committed-view
         (when (and namespace-id (offered? state namespace-id))
           (let [shown-view (view state)]
             {:namespace-id namespace-id
              :view shown-view
              :files (committed-measures state namespace-id shown-view)}))))

(defn- toggle-hides-new
  "Turns hiding the new code on or off, remembering it, and shows the
  committed page again in the new view."
  [state]
  (let [{toggled :state effects :effects} ((remembered-toggle :committed-hides-new? [:committed-hides-new?]) state)]
    {:state (if-let [namespace-id (get-in toggled [:committed-view :namespace-id])]
              (showing toggled namespace-id)
              toggled)
     :effects effects}))

(def handlers
  {:show-committed (quietly showing)
   :toggle-committed-hides-new toggle-hides-new})
