(ns codecloud.presentation.navigation
  "Lifting pages and folders, flying to them, jumping to definitions, and
  going back."
  (:require [codecloud.model.source :as source]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.jump-trail :as jump-trail]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.search :as search]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.slide-view :as slide-view]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]))

(defn- click-namespace
  "Sets it down when it is lifted."
  [state namespace-id]
  (cond
    (= namespace-id (:focused-id state))
    (changed (assoc state :focused-id nil :menu nil) [:set-down namespace-id])

    ;; A click counts a moment after the pointer rises, when the page may have
    ;; left the cloud.
    (not (contains? (:visible-ids state) namespace-id))
    (unchanged state)

    :else
    (let [[state source-effect] (shown/request-sources (repl-state/follow-page (assoc state :focused-id namespace-id :menu nil) namespace-id)
                                                       [namespace-id])]
      (changed state source-effect [:lift namespace-id]))))

(defn- fly-to-namespace [state namespace-id]
  (let [[settled lift-effects] (shown/set-down-everything (shown/stop-editing (assoc state :menu nil)))
        [state source-effect] (shown/request-sources (repl-state/follow-page settled namespace-id) [namespace-id])]
    (apply changed state (concat lift-effects [source-effect [:fly-to namespace-id]]))))

(defn- page-flight [state namespace-id]
  (let [[shown-state filter-effect] (shown/revealed state [namespace-id])
        {flown :state effects :effects} (fly-to-namespace shown-state namespace-id)]
    (apply changed flown filter-effect effects)))

(defn- frame-directory [state directory]
  (let [[settled lift-effects] (shown/set-down-everything (assoc state :menu nil))]
    (apply changed settled (conj lift-effects [:frame-directory directory]))))

(defn- folder-framing [state directory]
  (let [page-ids (visibility/pages-under (:snapshot state) directory)
        [shown-state filter-effect] (if (some (:visible-ids state) page-ids)
                                      [state nil]
                                      (shown/revealed state page-ids))
        {framed :state effects :effects} (frame-directory shown-state directory)]
    (apply changed framed filter-effect effects)))

(defn- departing
  "Notes the camera's view first, so the flight can be undone from the trail."
  [outcome place]
  (update outcome :effects #(into [[:note-departure place]] %)))

(defn- page-file-name [state namespace-id]
  (source/file-name (page/primary-path (get-in state [:snapshot :namespaces namespace-id]))))

(defn- go-to-page [state namespace-id]
  (let [file-name (page-file-name state namespace-id)]
    (departing (page-flight state namespace-id)
               {:namespace-id namespace-id :label file-name :description file-name})))

(defn- go-to-folder [state directory]
  (let [{:keys [prefix leaf]} (scene/directory-label directory (:cloud-name state))
        folder-name (str prefix leaf)]
    (departing (folder-framing state directory)
               {:folder directory :label folder-name :description (str "the folder " folder-name)})))

(defn- on-trail
  "`step` is jump-trail/jumped or jump-trail/walked. A place in the cloud is
  in the snapshot shown, unless it says otherwise."
  [state step left reached]
  (let [placed #(cond->> % (not (:tour %)) (merge {:snapshot-id (get-in state [:snapshot :id])}))]
    (update state :jump-trail step (placed left) (placed reached))))

(defn- with-jump
  "During a tour a jump shows on the slide, and `with-tour-steps` notes it."
  [state left reached]
  (cond-> state
    (and left (not (tour-state/touring? state))) (on-trail jump-trail/jumped left reached)))

(defn- named-view
  "The camera's own places have no name yet."
  [state {:keys [namespace-id label] :as place}]
  (let [on-page (some->> namespace-id (page-file-name state))]
    (cond-> place
      (nil? label) (assoc :label (or on-page "Earlier view") :description (or on-page "the earlier view")))))

(defn- departed [state {:keys [from to]}]
  (unchanged (on-trail state jump-trail/jumped (named-view state from) (named-view state to))))

(defn with-tour-steps
  "Puts each step on a tour on the trail, whatever took it: from slide to
  slide, to a definition looked up, and into and out of the tour. `before`
  is the state that the event of `outcome` came to."
  [before {after :state :as outcome}]
  (let [walked-already? (not (identical? (:jump-trail before) (:jump-trail after)))
        returned? (and (get-in before [:tours :returning-to]) (not (get-in after [:tours :returning-to])))]
    (if (or (tour-state/same-slide? before after) walked-already? returned?)
      outcome
      (let [left (tour-state/place before)
            reached (tour-state/place after)]
        (cond
          (and left reached) (update outcome :state on-trail jump-trail/walked left reached)
          reached (update outcome :effects conj [:note-departure reached])
          :else (update outcome :effects conj [:note-return left]))))))

(defn- show-made-by
  "`place` made a part of a model. A file without a page opens in the editor."
  [state {:keys [path line]} show-on-page]
  (let [state (assoc (shown/stop-editing state) :menu nil)]
    (if-let [namespace-id (some-> (:snapshot state) (file-texts/namespace-for-path path))]
      (show-on-page state {:namespace-id namespace-id :path path :line line})
      (changed state (send-effect :view/open-location {:path path :line line :column 1})))))

(defn- bring-code-to-part
  "Lifts the page that made it beside the model, at the line."
  [state part place]
  (show-made-by (assoc state :chosen-part part) place
                (fn [state {:keys [namespace-id] :as location}]
                  (let [[shown-state filter-effect] (shown/revealed state [namespace-id])
                        [requested source-effect] (shown/request-sources (assoc shown-state :focused-id namespace-id) [namespace-id])]
                    (changed requested filter-effect source-effect
                             [:lift-beside (assoc location :window-id (:window-id part))])))))

(defn- click-folder [state directory]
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
  "Closes what is open before setting anything down."
  [state]
  (cond
    (:editing state) (unchanged (shown/stop-editing state))
    (:menu state) (unchanged (assoc state :menu nil))
    (:windows-menu-open? state) (unchanged (assoc state :windows-menu-open? false))
    (:color-chooser state) (unchanged (assoc state :color-chooser nil))
    (:chosen-part state) (unchanged (assoc state :chosen-part nil))
    :else (set-down-one state)))

(defn- click-part
  "Chooses it, which marks the lines that made it, unless the click closes
  something first. `part` is {:window-id :name}."
  [state part]
  (let [before (dissoc state :chosen-part)
        {closed :state effects :effects} (click-empty before)]
    (if (and (= before closed) (empty? effects))
      (unchanged (assoc state :chosen-part (when (not= part (:chosen-part state)) part)))
      {:state closed :effects effects})))

(defn- escape
  "Closes one thing at a time, innermost first."
  [state]
  (cond
    (:menu state) (unchanged (assoc state :menu nil))
    (:color-chooser state) (unchanged (assoc state :color-chooser nil))
    (:windows-menu-open? state) (unchanged (assoc state :windows-menu-open? false))
    (get-in state [:find :open?]) (edit-session/close-find state)
    (and (tour-state/touring? state) (not (:editing state))) (tour-state/step-out state)
    (edit-session/without-results state) (unchanged (edit-session/without-results state))
    (:editing state) (unchanged (shown/stop-editing state))
    (get-in state [:search :open?]) (unchanged (assoc state :search search/closed))
    (seq (:open-panes state)) (unchanged (panes/first-closed state))
    (:chosen-part state) (unchanged (assoc state :chosen-part nil))
    (or (get-in state [:presence :following])
        (get-in state [:presence :awaiting])) (unchanged (update state :presence presence-state/stopped))
    :else (set-down-one state)))

;; Jumps to definitions

(defn- fly-to-definition [state {:keys [namespace-id snapshot-id] :as location}]
  (let [{state :state snapshot-effects :effects} (if snapshot-id
                                                   (shown/select-snapshot (assoc state :playing? false) snapshot-id)
                                                   (unchanged state))
        [settled lift-effects] (shown/set-down-everything (assoc state :menu nil))
        [state source-effect] (shown/request-sources settled [namespace-id])]
    (apply changed state (concat snapshot-effects lift-effects [source-effect [:fly-to-line location]]))))

(defn- show-definition
  "On its page, or during a tour on the slide. A location with :snapshot-id
  :working-tree leaves an earlier commit for the code now."
  [state location]
  (if (tour-state/touring? state)
    (tour-state/look-up state location)
    (fly-to-definition state location)))

(defn show-place
  "A hidden page shows again and lifts. One in view is approached at the line."
  [state place]
  (let [namespace-id (when (and (:path place) (:snapshot state)) (file-texts/namespace-for-path (:snapshot state) (:path place)))]
    (cond
      (nil? namespace-id) (unchanged state)
      (not (contains? (:visible-ids state) namespace-id)) (visit-namespace state namespace-id)
      :else (show-definition state {:namespace-id namespace-id :path (:path place) :line (max 1 (or (:line place) 1))}))))

(defn- leave-tour-for
  "From a slide to a page of the code as it is now, shown again when it is
  hidden."
  [state {:keys [namespace-id] :as place}]
  (let [slide (tour-state/place state)
        {left :state tour-effects :effects} (tour-state/leave-tour state)
        {now :state snapshot-effects :effects} (shown/select-snapshot (assoc left :playing? false) :working-tree)
        [shown-state filter-effect] (shown/revealed now [namespace-id])]
    {:state (cond-> shown-state slide (on-trail jump-trail/jumped slide place))
     :effects (into (vec tour-effects) (concat snapshot-effects (when filter-effect [filter-effect])))}))

(defn- leave-tour-for-page [state namespace-id]
  (let [file-name (source/file-name (page/primary-path (get-in state [:working-snapshot :namespaces namespace-id])))]
    (leave-tour-for state {:namespace-id namespace-id :label file-name :description file-name})))

(defn- go-to-code
  "From a slide to a line in the cloud."
  [state location]
  (let [{left :state effects :effects} (leave-tour-for state location)]
    (update (fly-to-definition left location) :effects #(into effects %))))

(defn- go-to-view
  "From a slide that shows the cloud into it, to the same view. A part that
  was lit stays lit."
  [state]
  (let [{:keys [window-id light]} (slide-view/wanted state)
        {left :state effects :effects} (tour-state/leave-tour state)]
    {:state (cond-> left (seq light) (assoc :chosen-part {:window-id window-id :name (first light)}))
     :effects (conj (vec effects) [:look-as-slide])}))

(defn- go-to-made-by [state place]
  (show-made-by state place
                (fn [state {:keys [path] :as location}]
                  (let [file-name (source/file-name path)]
                    (departing (show-place state place) (assoc location :label file-name :description file-name))))))

(defn- left-place
  "{:path :line :view :name}, or nil without a line."
  [state namespace-id {:keys [path line] :as from}]
  (when (and path line)
    (assoc from
           :namespace-id namespace-id
           :name (:name (definitions/enclosing-definition (:visible-snapshot state) namespace-id path line)))))

(defn- off-name
  "Drops answers still to come about the name too."
  [state]
  (-> state
      (update :preview preview-state/released :pointer)
      editor-features/without-hover
      (dissoc :pointed-name)))

(def ^:private most-choices 10)

(defn- exact-definitions
  "None on a page without an adapter."
  [state {written-name :name :keys [namespace-id language-id]}]
  (when-not (editor-features/reads-through-editor? language-id)
    (definitions/exact-choices (shown/name-snapshot state) namespace-id written-name most-choices)))

(defn- offer-definitions [state {written-name :name :keys [namespace-id x y from]} found]
  (let [state (update state :preview preview-state/released :pointer)]
    (unchanged (if (seq found)
                 (assoc state :menu {:kind :definitions :name written-name :choices found :x x :y y
                                     :from (left-place state namespace-id from)})
                 (with-notice (assoc state :menu nil) (str "No page shown defines " written-name "."))))))

(defn- jump-among
  "Flies to the only one, or offers several."
  [state {:keys [namespace-id from] :as request} [definition & others :as found]]
  (if (and definition (empty? others))
    (show-definition (-> state
                         (update :preview preview-state/released :pointer)
                         (with-jump (left-place state namespace-id from) definition))
                     definition)
    (offer-definitions state request found)))

(defn- jump-by-name
  "Only offers matches on pages out of reach, which may be something else."
  [state {written-name :name :keys [namespace-id] :as request}]
  (let [snapshot (shown/name-snapshot state)]
    (if-let [likely (seq (definitions/choices snapshot namespace-id written-name most-choices))]
      (jump-among state request (vec likely))
      (offer-definitions state request (definitions/distant-choices snapshot namespace-id written-name most-choices)))))

(defn- as-now
  "Where the code now has `definition`, from the snapshot `then`, on the
  same page."
  [then now {:keys [namespace-id] definition-name :name :as definition}]
  (let [page-itself #(definitions/page-start (:namespaces %) namespace-id)]
    (if (and (contains? (:namespaces now) namespace-id) (= definition (page-itself then)))
      [(page-itself now)]
      (definitions/on-page now namespace-id definition-name))))

(defn- jump-from-history
  "From a page of an earlier commit to what the name meant there, as it is
  now. Offers the pages it may have moved to, and stays in the commit when
  it is gone."
  [state {written-name :name :keys [namespace-id from] :as request}]
  (let [state (off-name state)
        then (:visible-snapshot state)
        now (:visible-snapshot (shown/visible-part state (:working-snapshot state)))
        in-code-now (partial mapv #(assoc % :snapshot-id :working-tree))
        meant (definitions/choices then namespace-id written-name most-choices)
        kept (into [] (comp (mapcat #(as-now then now %)) (distinct) (take most-choices)) meant)
        elsewhere (cond
                    (seq kept) []
                    (seq meant) (definitions/anywhere now (set (map :name meant)) most-choices)
                    ;; The page as it was says how its language finds names.
                    :else (definitions/distant-choices
                           (assoc-in now [:namespaces namespace-id] (get-in then [:namespaces namespace-id]))
                           namespace-id written-name most-choices))]
    (cond
      (seq kept) (jump-among state request (in-code-now kept))
      (or (seq elsewhere) (empty? meant)) (offer-definitions state request (in-code-now elsewhere))
      :else (let [definition (first meant)]
              (-> (with-notice state (str "No page shown defines " written-name " now. This is where it was."))
                  (with-jump (left-place state namespace-id from) definition)
                  (show-definition definition))))))

(defn- jump-from-now
  "By the page's imports, then the editor, then by name."
  [state request]
  (let [state (off-name state)
        exact (exact-definitions state request)
        [asked effect] (if (seq exact)
                         [state nil]
                         (editor-features/asked-about-name state :definition request [:editor-definition-answered request]))]
    (cond
      (seq exact) (jump-among state request exact)
      effect (changed asked effect)
      :else (jump-by-name state request))))

(defn- jump-to-name [state request]
  (if (and (shown/history? state) (not (tour-state/touring? state)))
    (jump-from-history state request)
    (jump-from-now state request)))

(defn- jump-to-choice [state location]
  (show-definition (with-jump state (get-in state [:menu :from]) location) location))

;; What the editor answers about a name, and its tabs

(defn- cloud-location
  "From the host's zero-based place, nil outside the pages shown."
  [state {:keys [path line]}]
  (when-let [page-id (editor-features/page-holding (shown/name-snapshot state) path)]
    {:namespace-id page-id :path path :line (inc line) :name (source/file-name path)}))

(defn- take-editor-definition
  "Opens a place outside the cloud in the editor. Falls back to the name alone."
  [state {:keys [namespace-id from] :as request} place]
  (if-let [location (when place (cloud-location state place))]
    (show-definition (with-jump state (left-place state namespace-id from) location) location)
    (if place
      (changed state (send-effect :view/open-location (-> (select-keys place [:path :uri])
                                                          (assoc :line (inc (:line place)) :column (inc (:column place 0))))))
      (jump-by-name state request))))

(defn- without-references
  "Goes to the definition where an adapter reads the page, else says `notice`."
  [state {:keys [language-id] :as request} notice]
  (if (editor-features/reads-through-editor? language-id)
    (unchanged (with-notice state notice))
    (jump-to-name state request)))

(defn- list-references [state request]
  (let [[asked effect] (editor-features/asked-about-name state :references request [:editor-references-answered request])]
    (if effect
      (changed asked effect)
      (without-references state request "The editor cannot list references here."))))

(defn- take-editor-references [state {written-name :name :keys [namespace-id x y from] :as request} places]
  (let [menu-limit 20
        choices (vec (take menu-limit (distinct (keep #(cloud-location state %) places))))
        no-uses (str "No page shown uses " written-name ".")]
    (cond
      (empty? places) (without-references state request no-uses)
      (empty? choices) (unchanged (with-notice state no-uses))
      :else
      (unchanged (assoc state :menu {:kind :references :name written-name :choices choices :x x :y y
                                     :from (left-place state namespace-id from)})))))

(defn- show-editor-tab
  "A text file as its page, an image, PDF, or notebook in a window."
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
   :editor-hover-answered (quietly editor-features/take-hover)
   :editor-definition-answered take-editor-definition
   :list-references list-references
   :editor-references-answered take-editor-references
   :show-editor-tab show-editor-tab})

;; Back and forward along the trail of jumps

(defn- reach
  "A page gone from the cloud is named in a notice."
  [state place]
  (let [namespace-id (:namespace-id place)]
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

(defn- reaching [{:keys [state effects]} place]
  (update (reach state place) :effects #(into (vec effects) %)))

(defn- travel
  "`trail` is the trail after the step. A place in a commit still to be
  read is reached once that shows, and one in the cloud ends a tour."
  [state {:keys [snapshot-id tour] :as place} trail]
  (let [stepped (-> state
                    (assoc :menu nil :jump-trail trail :playing? false)
                    (update :preview preview-state/released :pointer))]
    (if tour
      (tour-state/return-to stepped place)
      (let [{in-cloud :state tour-effects :effects} (tour-state/leave-tour stepped)
            selected (update (shown/select-snapshot in-cloud (or snapshot-id (get-in state [:snapshot :id])))
                             :effects #(into (vec tour-effects) %))]
        (if (shown/awaiting-snapshot? (:state selected))
          (assoc-in selected [:state :awaited-place] place)
          (reaching selected place))))))

(defn reach-awaited
  "Only in the commit it belongs to, since another may show meanwhile."
  [{{:keys [snapshot awaited-place]} :state :as outcome}]
  (if (and awaited-place (= (:id snapshot) (:snapshot-id awaited-place)))
    (reaching (assoc-in outcome [:state :awaited-place] nil) awaited-place)
    outcome))

(defn- go-back [state]
  (let [trail (:jump-trail state)]
    (if-let [place (jump-trail/back-place trail)]
      (travel state place (jump-trail/stepped-back trail))
      (unchanged state))))

(defn- go-forward [state]
  (let [trail (:jump-trail state)]
    (if-let [place (jump-trail/forward-place trail)]
      (travel state place (jump-trail/stepped-forward trail))
      (unchanged state))))

;; What the inspect key shows of the name under the pointer

(defn- place-of [{:keys [path line column]}]
  [path line column])

(defn- open-preview
  "Draws at the zoom of the grid cell the name is in."
  [state {written-name :name cell-zoom :zoom :keys [namespace-id x y]} found]
  (let [choice (first found)
        [requested source-effect] (shown/request-sources state [(:namespace-id choice)])]
    (changed (update requested :preview preview-state/opened
                     {:name written-name :namespace-id namespace-id :choice choice :others (dec (count found))
                      :x x :y y :zoom (or cell-zoom 1) :hold :pointer})
             source-effect)))

(defn- show-hover [state request]
  (let [[asked effect] (editor-features/asked-hover state request)]
    (changed asked effect)))

(defn- preview-likely [state {written-name :name :keys [namespace-id] :as request}]
  (if-let [found (seq (definitions/choices (shown/name-snapshot state) namespace-id written-name most-choices))]
    (open-preview state request found)
    (show-hover state request)))

(defn- preview-name
  "Looks in the same order as `jump-to-name`, and falls back to the editor's hover."
  [state request]
  (let [state (assoc (off-name state) :pointed-name (place-of request))
        previews? (display-settings/definition-preview? state)
        exact (exact-definitions state request)
        [asked effect] (if (and previews? (empty? exact))
                         (editor-features/asked-about-name state :definition request [:editor-preview-answered request])
                         [state nil])]
    (cond
      (not previews?) (if (seq exact) (unchanged state) (show-hover state request))
      (seq exact) (open-preview state request exact)
      effect (changed asked effect)
      :else (preview-likely state request))))

(defn- take-previewed-definition
  "Only if the pointer still rests on the name."
  [state {written-name :name :as request} place]
  (let [location (when place (cloud-location state place))
        definition (when location (definitions/definition-at (shown/name-snapshot state) location written-name))]
    (cond
      (not= (place-of request) (:pointed-name state)) (unchanged state)
      definition (open-preview state request [definition])
      place (show-hover state request)
      :else (preview-likely state request))))

(def handlers
  (merge editor-feature-handlers
         {:hover (quietly (fn [state namespace-id] (assoc state :hovered-id namespace-id)))
          :click-namespace (fn [state namespace-id]
                             (let [editing-id (get-in state [:editing :namespace-id])]
                               (cond
                                 ;; A click on the lifted page being edited, off
                                 ;; its code, changes nothing.
                                 (and (= namespace-id editing-id) (= namespace-id (:focused-id state))) (unchanged state)
                                 (= namespace-id editing-id) (click-namespace state namespace-id)
                                 :else (click-namespace (shown/stop-editing state) namespace-id))))
          :double-click-namespace fly-to-namespace
          :click-folder click-folder
          :visit-namespace visit-namespace
          :go-to-page go-to-page
          :go-to-folder go-to-folder
          :go-to-code go-to-code
          :go-to-view go-to-view
          :leave-tour-for-page leave-tour-for-page
          :departed departed
          :click-empty click-empty
          :click-part click-part
          :bring-code-to-part bring-code-to-part
          :go-to-made-by go-to-made-by
          :escape escape
          :show-definition show-definition
          :show-place show-place
          :jump-to-name jump-to-name
          :jump-to-choice jump-to-choice
          :go-back go-back
          :go-forward go-forward
          :preview-name preview-name
          :editor-preview-answered take-previewed-definition
          :end-preview (quietly off-name)
          :scroll-preview (quietly (fn [state {:keys [lines line-count most-rows]}]
                                     (update state :preview preview-state/scrolled lines line-count most-rows)))
          :need-sources (fn [state namespace-ids]
                          (let [[state source-effect] (shown/request-sources state namespace-ids)
                                [state now-effect] (committed-view/request-text-now state namespace-ids)]
                            (changed state source-effect now-effect)))
          :dive (fn [state {:keys [path line column]}]
                  (changed (shown/stop-editing (assoc state :menu nil))
                           (send-effect :view/open-location (cond-> {:path path :line line :column (or column 1)}
                                                              (shown/history? state) (assoc :snapshot-id (get-in state [:snapshot :id]))))))
          :frame-all (fn [state] (changed (assoc state :focused-id nil :lifted-folder nil :menu nil) [:frame-all]))
          :frame-directory frame-directory}))
