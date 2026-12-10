(ns codecloud.presentation.navigation
  "Moving through the cloud by lifting pages and folders, flying to them,
  jumping to definitions through the cloud or the editor's language
  features, and going back and forward along the trail of jumps."
  (:require [codecloud.model.source :as source]
            [codecloud.presentation.asking :as asking]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.jump-trail :as jump-trail]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.search :as search]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]))

(defn- click-namespace
  "Lifts the clicked page, or sets it down when lifted."
  [state namespace-id]
  (cond
    (= namespace-id (:focused-id state))
    (changed (assoc state :focused-id nil :menu nil) [:set-down namespace-id])

    ;; A click lands a moment after the pointer rises, by which time the
    ;; page may have left the cloud.
    (not (contains? (shown/visible-ids state) namespace-id))
    (unchanged state)

    :else
    (let [[state source-effect] (shown/request-sources (repl-state/follow-page (assoc state :focused-id namespace-id :menu nil) namespace-id)
                                                       [namespace-id])]
      (changed state source-effect [:lift namespace-id]))))

(defn- fly-to-namespace [state namespace-id]
  (let [[settled lift-effects] (shown/set-down-everything (shown/stop-editing (assoc state :menu nil)))
        [state source-effect] (shown/request-sources (repl-state/follow-page settled namespace-id) [namespace-id])]
    (apply changed state (concat lift-effects [source-effect [:fly-to namespace-id]]))))

(defn- page-flight
  "Flies to page `namespace-id`, showing it first when the view hides it."
  [state namespace-id]
  (let [[shown-state filter-effect] (shown/revealed state [namespace-id])
        {flown :state effects :effects} (fly-to-namespace shown-state namespace-id)]
    (apply changed flown filter-effect effects)))

(defn- frame-directory [state directory]
  (let [[settled lift-effects] (shown/set-down-everything (assoc state :menu nil))]
    (apply changed settled (conj lift-effects [:frame-directory directory]))))

(defn- folder-framing
  "Frames folder `directory`, showing its pages first when the view hides
  every one."
  [state directory]
  (let [page-ids (visibility/pages-under (:snapshot state) directory)
        [shown-state filter-effect] (if (some (shown/visible-ids state) page-ids)
                                      [state nil]
                                      (shown/revealed state page-ids))
        {framed :state effects :effects} (frame-directory shown-state directory)]
    (apply changed framed filter-effect effects)))

(defn- departing
  "`outcome`, a handler's state and effects, with the camera's view noted
  first, so the flight after it joins the trail of jumps toward `place`."
  [outcome place]
  (update outcome :effects #(into [[:note-departure place]] %)))

(defn- page-file-name [state namespace-id]
  (source/file-name (:path (page/primary-file (get-in state [:snapshot :namespaces namespace-id])))))

(defn- go-to-page
  "Flies to page `namespace-id` as a file of the Views pane asks, the
  flight joining the trail of jumps."
  [state namespace-id]
  (let [file-name (page-file-name state namespace-id)]
    (departing (page-flight state namespace-id)
               {:namespace-id namespace-id :label file-name :description file-name})))

(defn- go-to-folder
  "Frames folder `directory` as a folder of the Views pane asks, the
  flight joining the trail of jumps."
  [state directory]
  (let [{:keys [prefix leaf]} (scene/directory-label directory (:cloud-name state))
        folder-name (str prefix leaf)]
    (departing (folder-framing state directory)
               {:folder directory :label folder-name :description (str "the folder " folder-name)})))

(defn- departed
  "Joins the trail with the go-to from `from`, the view the renderer noted
  as the camera left it, to `to`."
  [state {:keys [from to]}]
  (let [on-page (some->> (:namespace-id from) (page-file-name state))]
    (unchanged (update state :jump-trail jump-trail/jumped
                       (assoc from :label (or on-page "Earlier view") :description (or on-page "the earlier view"))
                       to))))

(defn- click-folder
  "Lifts the clicked folder, or sets it down when lifted."
  [state directory]
  (if (= directory (:lifted-folder state))
    (changed (assoc state :lifted-folder nil :menu nil) [:set-down-folder directory])
    (let [{:keys [focused-id lifted-folder]} state]
      (changed (assoc state :lifted-folder directory :focused-id nil :menu nil)
               (when focused-id [:set-down focused-id])
               (when lifted-folder [:set-down-folder lifted-folder])
               [:lift-folder directory]))))

(defn- visit-namespace [state namespace-id]
  (let [[shown-state filter-effect] (shown/revealed state [namespace-id])
        [state source-effect] (shown/request-sources (assoc shown-state :focused-id namespace-id :menu nil) [namespace-id])]
    (changed state filter-effect source-effect [:lift namespace-id])))

(defn- set-down-one [state]
  (cond
    (:focused-id state) (changed (assoc state :focused-id nil) [:set-down (:focused-id state)])
    (:lifted-folder state) (changed (assoc state :lifted-folder nil) [:set-down-folder (:lifted-folder state)])
    :else (unchanged state)))

(defn- click-empty
  "Closes what a click on the sky closes first, then sets down what is
  lifted."
  [state]
  (cond
    (:editing state) (unchanged (shown/stop-editing state))
    (:menu state) (unchanged (assoc state :menu nil))
    (:windows-menu-open? state) (unchanged (assoc state :windows-menu-open? false))
    (:color-chooser state) (unchanged (assoc state :color-chooser nil))
    :else (set-down-one state)))

(defn- escape
  "Closes the innermost open thing, the find counting as one and inline
  results and notices as another, then stops following an agent or
  waiting for one, then sets down what is lifted."
  [state]
  (cond
    (:menu state) (unchanged (assoc state :menu nil))
    (:color-chooser state) (unchanged (assoc state :color-chooser nil))
    (get-in state [:find :open?]) (edit-session/close-find state)
    (edit-session/without-results state) (unchanged (edit-session/without-results state))
    (:editing state) (unchanged (shown/stop-editing state))
    (get-in state [:search :open?]) (unchanged (assoc state :search search/closed))
    (:views-open? state) (unchanged (assoc state :views-open? false))
    (:arrange-open? state) (unchanged (assoc state :arrange-open? false))
    (get-in state [:presence :pane-open?]) (unchanged (assoc-in state [:presence :pane-open?] false))
    (get-in state [:assistant :open?]) (unchanged (assoc-in state [:assistant :open?] false))
    (or (get-in state [:presence :following])
        (get-in state [:presence :awaiting])) (unchanged (update state :presence presence-state/stopped))
    :else (set-down-one state)))

;; Jumps to definitions

(defn- show-definition [state {:keys [namespace-id] :as location}]
  (let [[settled lift-effects] (shown/set-down-everything (assoc state :menu nil))
        [state source-effect] (shown/request-sources settled [namespace-id])]
    (apply changed state (concat lift-effects [source-effect [:fly-to-line location]]))))

(defn show-place
  "Takes the camera to `place`, {:path :line}. A page the filter hides
  shows again and lifts, and a page in view is approached at the line,
  with everything set down. A place no page holds changes nothing."
  [state place]
  (let [namespace-id (when (and (:path place) (:snapshot state)) (shown/namespace-for-path (:snapshot state) (:path place)))]
    (cond
      (nil? namespace-id) (unchanged state)
      (not (contains? (shown/visible-ids state) namespace-id)) (visit-namespace state namespace-id)
      :else (show-definition state {:namespace-id namespace-id :path (:path place) :line (max 1 (or (:line place) 1))}))))

(defn- left-place
  "The place a jump leaves on page `namespace-id`, `from` being the file
  and line under the pointer with the camera's view, {:path :line :view},
  named for the definition holding the line, or nil without a line."
  [state namespace-id {:keys [path line] :as from}]
  (when (and path line)
    (assoc from
           :namespace-id namespace-id
           :name (:name (definitions/enclosing-definition (:visible-snapshot state) namespace-id path line)))))

(defn- with-jump
  "The state with a jump from `left`, when known, to `location` on the
  trail walked back and forward."
  [state left location]
  (cond-> state left (update :jump-trail jump-trail/jumped left location)))

(defn- jump-to-name
  "Flies to the definition of a name on a page, offers a menu when it could
  mean several, or says none is shown. The jump joins the trail, and a
  preview the pointer held closes."
  [state {written-name :name :keys [namespace-id x y from]}]
  (let [menu-limit 10
        found (definitions/choices (:visible-snapshot state) namespace-id written-name menu-limit)
        left (left-place state namespace-id from)
        state (update state :preview preview-state/released :pointer)]
    (case (count found)
      0 (unchanged (with-notice (assoc state :menu nil) (str "No page shown defines " written-name ".")))
      1 (show-definition (with-jump state left (first found)) (first found))
      (unchanged (assoc state :menu {:kind :definitions :name written-name :choices found :x x :y y :from left})))))

(defn- jump-to-choice
  "Flies to the definition chosen in the menu a name's jump offered, the
  jump joining the trail."
  [state location]
  (show-definition (with-jump state (get-in state [:menu :from]) location) location))

;; Jumps through the editor's language features, for pages read
;; through the editor, and its tabs

(defn- cloud-location
  "Where the host's zero-based `place` lies in the cloud, as a definition
  sits, {:namespace-id :path :line}, or nil outside the pages shown."
  [state {:keys [path line]}]
  (when-let [page-id (editor-features/page-holding (:visible-snapshot state) path)]
    {:namespace-id page-id :path path :line (inc line) :name (source/file-name path)}))

(defn- jump-through-editor
  "Asks the editor where the name in `request` is defined, falling back on
  the cloud's own reading of names when the host cannot answer."
  [state {:keys [path line column] :as request}]
  (let [[asked effect] (asking/asked state :definition {:path path :line line :column column}
                                     [:editor-definition-answered request])]
    (if effect
      (changed asked effect)
      (jump-to-name state request))))

(defn- take-editor-definition
  "Flies to where the editor says the name in `request` is defined, opens
  a place outside the cloud in the editor, or reads the name the cloud's
  own way when the editor knows nothing of it."
  [state {:keys [namespace-id from] :as request} place]
  (if-let [location (when place (cloud-location state place))]
    (show-definition (with-jump state (left-place state namespace-id from) location) location)
    (if place
      (changed state (send-effect :view/open-location {:path (:path place) :line (inc (:line place)) :column (inc (:column place 0))}))
      (jump-to-name state request))))

(defn- list-references
  "Asks the editor where the name in `request` is used."
  [state {:keys [path line column] :as request}]
  (let [[asked effect] (asking/asked state :references {:path path :line line :column column}
                                     [:editor-references-answered request])]
    (if effect
      (changed asked effect)
      (unchanged (with-notice state "The editor cannot list references here.")))))

(defn- take-editor-references
  "Offers a menu of the places in the cloud where the editor says the name
  in `request` is used."
  [state {written-name :name :keys [namespace-id x y from]} places]
  (let [menu-limit 20
        choices (vec (take menu-limit (distinct (keep #(cloud-location state %) places))))]
    (if (empty? choices)
      (unchanged (with-notice state (str "No page shown uses " written-name ".")))
      (unchanged (assoc state :menu {:kind :references :name written-name :choices choices :x x :y y
                                     :from (left-place state namespace-id from)})))))

(defn- show-editor-tab
  "Shows what a VS Code tab shows: a text editor's file as its page, an
  image, PDF, or notebook in a window, as the tab renders it, and any
  other file as its page or else in VS Code."
  [state {:keys [path window text?]}]
  (let [closed (assoc state :windows-menu-open? false)
        page-id (editor-features/page-holding (:visible-snapshot state) path)]
    (cond
      (and text? page-id) (fly-to-namespace closed page-id)
      window (windows-state/open-window closed window)
      page-id (fly-to-namespace closed page-id)
      :else (changed closed (send-effect :view/reveal-tab {:path path})))))

(def ^:private editor-feature-handlers
  {:editor-answered (quietly editor-features/take-answer)
   :editor-hover (fn [state request]
                   (let [[asked effect] (editor-features/asked-hover state request)]
                     (changed asked effect)))
   :editor-hover-answered (quietly editor-features/take-hover)
   :end-editor-hover (quietly editor-features/without-hover)
   :jump-through-editor jump-through-editor
   :editor-definition-answered take-editor-definition
   :list-references list-references
   :editor-references-answered take-editor-references
   :show-editor-tab show-editor-tab})

;; Back and forward along the trail of jumps

(defn- travel
  "Goes to `place`, back or forward along the trail of jumps, `trail`
  being the trail after the step. A page the filter hides shows again,
  and a page gone from the cloud is named in a notice."
  [state place trail]
  (let [namespace-id (:namespace-id place)
        state (-> state
                  (assoc :menu nil :jump-trail trail)
                  (update :preview preview-state/released :pointer))]
    (cond
      (:camera place) (let [[settled lift-effects] (shown/set-down-everything state)]
                        (apply changed settled (conj lift-effects [:fly-to-view (:camera place)])))
      (:folder place) (folder-framing state (:folder place))
      (not (contains? (get-in state [:snapshot :namespaces]) namespace-id))
      (unchanged (with-notice state (str (or (:label place) (source/file-name (:path place))) " is no longer in the cloud.")))
      (not (or (:line place) (:view place))) (page-flight state namespace-id)
      :else (let [[shown filter-effect] (shown/revealed state [namespace-id])
                  [settled lift-effects] (shown/set-down-everything shown)
                  [requested source-effect] (shown/request-sources settled [namespace-id])]
              (apply changed requested (concat [filter-effect] lift-effects [source-effect [:return-to place]]))))))

(defn- go-back
  "Returns to where the last jump left, when a jump lies behind."
  [state]
  (let [trail (:jump-trail state)]
    (if-let [place (jump-trail/back-place trail)]
      (travel state place (jump-trail/stepped-back trail))
      (unchanged state))))

(defn- go-forward
  "Takes the next jump again, when one lies ahead."
  [state]
  (let [trail (:jump-trail state)]
    (if-let [place (jump-trail/forward-place trail)]
      (travel state place (jump-trail/stepped-forward trail))
      (unchanged state))))

;; Definition previews

(defn- preview-name
  "Previews the definition a Ctrl-click would reach, while the pointer rests
  on a name with the inspect key held, asking the host for missing text.
  The preview draws its code at the zoom of the grid cell the name is in,
  given as :zoom. A held preview closes over an undefined name or with
  previews off."
  [state {written-name :name cell-zoom :zoom :keys [namespace-id x y]}]
  (let [most-choices 10
        released (update state :preview preview-state/released :pointer)
        found (when (display-settings/definition-preview? state)
                (definitions/choices (:visible-snapshot state) namespace-id written-name most-choices))]
    (if-let [choice (first found)]
      (let [[requested source-effect] (shown/request-sources released [(:namespace-id choice)])]
        (changed (update requested :preview preview-state/opened
                         {:name written-name :namespace-id namespace-id :choice choice :others (dec (count found))
                          :x x :y y :zoom (or cell-zoom 1) :hold :pointer})
                 source-effect))
      (unchanged released))))

(def handlers
  (merge editor-feature-handlers
         {:hover (quietly (fn [state namespace-id] (assoc state :hovered-id namespace-id)))
          :click-namespace (fn [state namespace-id]
                             (let [editing-id (get-in state [:editing :namespace-id])]
                               (cond
                                 ;; A click on the lifted page being edited, off its
                                 ;; code, leaves it lifted with the caret in place.
                                 (and (= namespace-id editing-id) (= namespace-id (:focused-id state))) (unchanged state)
                                 (= namespace-id editing-id) (click-namespace state namespace-id)
                                 :else (click-namespace (shown/stop-editing state) namespace-id))))
          :double-click-namespace fly-to-namespace
          :click-folder click-folder
          :visit-namespace visit-namespace
          :go-to-page go-to-page
          :go-to-folder go-to-folder
          :departed departed
          :click-empty click-empty
          :escape escape
          :show-definition show-definition
          :show-place show-place
          :jump-to-name jump-to-name
          :jump-to-choice jump-to-choice
          :go-back go-back
          :go-forward go-forward
          :preview-name preview-name
          :end-preview (quietly #(update % :preview preview-state/released :pointer))
          :scroll-preview (quietly (fn [state {:keys [lines line-count most-rows]}]
                                     (update state :preview preview-state/scrolled lines line-count most-rows)))
          :need-sources (fn [state namespace-ids]
                          (let [[state source-effect] (shown/request-sources state namespace-ids)]
                            (changed state source-effect)))
          :dive (fn [state {:keys [path line column]}]
                  (changed (shown/stop-editing (assoc state :menu nil))
                           (send-effect :view/open-location {:path path :line line :column (or column 1)})))
          :frame-all (fn [state] (changed (assoc state :focused-id nil :lifted-folder nil :menu nil) [:frame-all]))
          :frame-directory frame-directory}))
