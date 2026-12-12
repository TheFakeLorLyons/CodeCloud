(ns codecloud.render.app
  "Wires the interface state to the three.js scene, overlay, input, and
  frame loop. The transport offers :send!, :subscribe!, :view-state, and
  :save-view-state!."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.focus :as focus]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.sky-state :as sky-state]
            [codecloud.presentation.ui-state :as ui-state]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.protocol :as protocol]
            [codecloud.render.backdrop :as backdrop]
            [codecloud.render.camera :as camera]
            [codecloud.render.edges :as edges]
            [codecloud.render.editing-view :as editing-view]
            [codecloud.render.find-view :as find-view]
            [codecloud.render.flights :as flights]
            [codecloud.render.folders :as folders]
            [codecloud.render.gestures :as gestures]
            [codecloud.render.grid :as grid]
            [codecloud.render.hud :as hud]
            [codecloud.render.inspect-view :as inspect-view]
            [codecloud.render.labels :as labels]
            [codecloud.render.navigation :as navigation]
            [codecloud.render.overlay :as overlay]
            [codecloud.render.pages :as pages]
            [codecloud.render.placement :as placement]
            [codecloud.render.presence-view :as presence-view]
            [codecloud.render.problems :as problems]
            [codecloud.render.results :as results]
            [codecloud.render.sessions :as sessions]
            [codecloud.render.text :as text]
            [codecloud.render.typing :as typing]
            [codecloud.render.windows :as windows]
            ["three" :as three]))

(defn- reduced-motion? []
  (.-matches (js/window.matchMedia "(prefers-reduced-motion: reduce)")))

(defn- local-hour []
  (let [now (js/Date.)]
    (+ (.getHours now) (/ (.getMinutes now) 60))))

;; Keeping the scene in line with the state

(declare run-effect!)

(def ^:private overlay-only-keys
  "State only the panes and bars over the cloud show, whose changes leave
  the drawing of the cloud as it was, such as output arriving in a shell
  tab."
  #{:repl :assistant :status :notices :agents :commits :history-status :arrange-open? :totals-open?
    :title-summary-hidden? :inspector-minimized? :inspector-hidden? :named-views :views-open? :open-folders :menu
    :legend-open? :chord :ignored-open? :ignored-listing :open-ignored-folders :windows-menu-open? :requested-sources
    :jump-trail :preview})

(defn- cloud-touched?
  "True when a state change reaches what the cloud draws."
  [before after]
  (not (every? (fn [[state-key value]]
                 (or (contains? overlay-only-keys state-key) (identical? value (get before state-key))))
               after)))

(defn- keep-drawing!
  "Draws every frame the display offers for a moment after now, as after
  anything the viewer sees change."
  [app]
  (let [linger-milliseconds 500]
    (swap! (:frame app) assoc :busy-until (+ (js/performance.now) linger-milliseconds))))

(defn- editing-moved?
  "True when the caret, the selection, or the text being edited changed."
  [before after]
  (let [path (get-in after [:editing :path])
        before-buffer (get-in before [:buffers path])
        after-buffer (get-in after [:buffers path])]
    (and after-buffer
         (or (not= path (get-in before [:editing :path]))
             (not (identical? (:lines before-buffer) (:lines after-buffer)))
             (not= (:caret before-buffer) (:caret after-buffer))
             (not= (:anchor before-buffer) (:anchor after-buffer))))))

(defn- buffer-lines
  "The lines of each open buffer by path, which a moved caret leaves as
  they were."
  [state]
  (reduce-kv (fn [by-path path buffer] (assoc by-path path (:lines buffer))) {} (:buffers state)))

(defn- sync-view!
  "Brings the scene and overlay in line with a state change, rebuilding page
  bases only when what shows or how changes. While a file is edited, a new
  snapshot leaves the layout still under the caret."
  [app before after]
  (let [frame (:frame app)
        shown (:visible-snapshot after)
        character-width (:character-width @frame)
        width-changed? (not= character-width (:visuals-character-width @frame))
        shown-changed? (not (identical? (:visible-snapshot before) shown))
        arrangement-changed? (not= (:arrangement before) (:arrangement after))
        pairing-changed? (not= (:header-mode before) (:header-mode after))
        layout-changed? (or shown-changed? width-changed? arrangement-changed? pairing-changed? (nil? (:bases @frame)))
        look-changed? (or layout-changed? (not= (scene/look-inputs before) (scene/look-inputs after)))
        buffers-changed? (or (and (not (identical? (:buffers before) (:buffers after)))
                                  (not= (buffer-lines before) (buffer-lines after)))
                             (not= (:editing before) (:editing after)))
        pinned-ids (windows-state/pinned-page-ids after)
        pinned-changed? (not= (windows-state/pinned-page-ids before) pinned-ids)
        committed-view (:committed-view after)
        committed-changed? (not= (:committed-view before) committed-view)]
    (when committed-changed?
      ;; What lies under the pointer moved with the page's new shape.
      (swap! frame assoc-in [:pointer :moved?] true))
    (when (and (or look-changed? buffers-changed? pinned-changed? committed-changed?) shown)
      (let [previous-visuals (:visuals @frame)
            visible-ids (shown/visible-ids after)
            bases (if layout-changed?
                    (cond-> (scene/page-bases shown (:arrangement after) visible-ids character-width)
                      (pairing/pairs? (:arrangement after) (:header-mode after)) pairing/paired)
                    (:bases @frame))
            plain-visuals (if look-changed?
                            (scene/page-visuals shown after bases)
                            (:plain-visuals @frame))
            visuals (cond-> (scene/shaped-by-buffers plain-visuals after character-width)
                      committed-view (scene/shaped-as-committed committed-view character-width)
                      (or (seq (:buffers after)) committed-view) pairing/reshaped
                      (seq pinned-ids) (scene/pinned-shapes pinned-ids character-width))
            held? (and (:editing after) shown-changed? (not width-changed?) (not arrangement-changed?)
                       (not pairing-changed?) (= visible-ids (:placed-ids @frame)))
            place! (fn [rebuild]
                     (placement/sync! app {:visuals visuals
                                           :previous-visuals previous-visuals
                                           :snapshot shown
                                           :visible-ids visible-ids
                                           :arrangement-key (:arrangement after)
                                           :rebuild rebuild})
                     (swap! frame assoc :placed-ids visible-ids :placement-held? false))]
        (swap! frame assoc
               :bases bases
               :plain-visuals plain-visuals
               :visuals visuals
               :directory-visuals (scene/directory-visuals visuals (:cloud-name after))
               :visuals-character-width character-width)
        (cond
          held? (swap! frame assoc :placement-held? true)
          layout-changed? (place! (cond (or width-changed? pairing-changed?) :always
                                        shown-changed? :new-snapshot))
          (and (:placement-held? @frame) (not (:editing after))) (place! :new-snapshot))
        (pages/sync-pages! (:page-layer app) visuals)
        (when look-changed?
          (edges/sync-edges! (:edge-layer app) (scene/edge-visuals shown after visible-ids)))))
    (when (not= (:spread before) (:spread after))
      (placement/aim-spacing! app (:spread after)))
    (when (editing-moved? before after)
      (swap! frame assoc :caret-changed-at (js/performance.now)))
    (when (cloud-touched? before after)
      (keep-drawing! app))
    (when-not (identical? before after)
      (typing/sync-input! (:input app) after)
      (editing-view/forget-settled! app (:buffers after))
      (hud/update-hud! (:hud app) after)
      (sessions/sync! (:sessions app) app after))))

(defn dispatch!
  "Applies an event to the interface state, updates the view, and carries
  out the resulting effects."
  [app event]
  (let [before @(:state app)
        {:keys [state effects]} (ui-state/handle before event)]
    (reset! (:state app) state)
    (sync-view! app before state)
    (doseq [effect effects]
      (run-effect! app effect))))

(defn- run-effect! [app [effect-kind payload]]
  (when (contains? #{:fly-to :fly-to-line :return-to :fly-to-view :fly-to-window :frame-all :frame-directory :arrive} effect-kind)
    (placement/presettle! app)
    ;; A flight takes the camera as the viewer's own moves do, so a
    ;; refit asked for before it never pulls the camera away after.
    (swap! (:frame app) assoc :user-moved? true :last-interaction (js/performance.now)))
  (case effect-kind
    :send ((get-in app [:transport :send!]) payload)
    :lift (flights/lift-page! app payload)
    :set-down (flights/set-down! app :page)
    :lift-folder (flights/lift-folder! app payload)
    :set-down-folder (flights/set-down! app :folder)
    :fly-to (flights/fly-to-page! app payload)
    :fly-to-line (let [following? (= :following (:framing payload))
                       ;; Following an agent keeps more of the page in view
                       ;; than flying to a place the viewer chose.
                       reading-share (if following? 0.6 0.85)]
                   ;; An agent reading a file whole is followed to the
                   ;; whole page, since no line is where it reads.
                   (if (and following? (:whole? payload))
                     (flights/fly-to-page! app (:namespace-id payload))
                     (flights/fly-to-line! app payload reading-share 1.1)))
    ;; Back or forward along the jumps, framed as the jump itself framed
    ;; its definition.
    :return-to (flights/return-to! app payload 0.85 1.1)
    :fly-to-view (flights/fly-to-view! app payload 1.1)
    :note-departure (dispatch! app [:departed {:from (gestures/departure app) :to payload}])
    :reveal-line (flights/reveal-line! app payload)
    :focus-find (hud/focus-find! (:hud app) payload)
    :focus-editor (typing/focus! (:input app))
    :frame-all (do (flights/set-down-everything! app)
                   (flights/frame-everything! app 1.0))
    :frame-directory (flights/frame-directory! app payload)
    :fly-to-window (windows/fly-to! (:windows app) app payload)
    :refit (flights/refit-later! app)
    :arrive (flights/arrive! app payload)
    :return-from-dive (flights/return-from-dive! app)
    :later (js/setTimeout #(dispatch! app (:event payload)) (:milliseconds payload))
    :clear-terminal (sessions/clear! (:sessions app) payload)
    nil))

;; Source text

(defn- source-keys-of
  "Source keys of every namespace in `snapshot`, kept while the snapshot
  shows, so frames look text up without building keys again."
  [app snapshot]
  (let [{:keys [source-keys-for source-keys]} @(:frame app)]
    (if (identical? source-keys-for snapshot)
      source-keys
      (let [computed (into {}
                           (map (fn [namespace-id] [namespace-id (shown/source-key snapshot namespace-id)]))
                           (keys (:namespaces snapshot)))]
        (swap! (:frame app) assoc :source-keys-for snapshot :source-keys computed)
        computed))))

(defn- with-host-tokens
  "`source` whose files carry the tokens the host gave for their content,
  from VS Code's grammar and its language features."
  [state source node]
  (let [content-keys (into {} (map (juxt :path :content-key)) (:files node))
        kept-tokens (fn [intent path] (seq (editor-features/kept state intent path (get content-keys path))))]
    (update source :files (partial mapv (fn [{:keys [path] :as file}]
                                          (let [syntax-tokens (kept-tokens :syntax-tokens path)
                                                semantic-tokens (kept-tokens :semantic-tokens path)]
                                            (cond-> file
                                              syntax-tokens (assoc :syntax-tokens syntax-tokens)
                                              semantic-tokens (assoc :semantic-tokens semantic-tokens))))))))

(defn- with-change-bases
  "`source` whose changed files carry the committed text to tint their lines
  against."
  [source node]
  (let [base-texts (into {} (keep (fn [{:keys [path base-text]}] (when base-text [path base-text]))) (:files node))]
    (cond-> source
      (seq base-texts) (update :files (partial mapv (fn [{:keys [path] :as file}]
                                                     (if-let [base-text (get base-texts path)]
                                                       (assoc file :base-text base-text)
                                                       file)))))))

(defn- committed-source
  "The source of the page shown as committed, as {:source-key :lines},
  built once while the same committed view shows the same text. Both
  versions are lexed by the built-in lexicons, so they color alike."
  [{:keys [frame]} committed-view node files buffers]
  (let [inputs (into [committed-view files] (map #(get-in buffers [(:path %) :lines])) (:files node))
        {cached-inputs :inputs cached-source :source} (:committed-source @frame)]
    (if (and cached-source (= (count inputs) (count cached-inputs)) (every? true? (map identical? inputs cached-inputs)))
      cached-source
      (let [lines (pages/panel-lines (:files (with-change-bases {:files files} node))
                                     (fn [{:keys [path language text]}]
                                       (if-let [buffer-lines (get-in buffers [path :lines])]
                                         (highlight/tokenize-lines (or language :plain) buffer-lines)
                                         (text/tokenize-source (or language :plain) (or text ""))))
                                     (:view committed-view))
            build-number (:committed-builds (swap! frame update :committed-builds (fnil inc 0)))
            source {:source-key [:committed (:namespace-id committed-view) build-number] :lines lines}]
        (swap! frame assoc :committed-source {:inputs inputs :source source})
        source))))

(defn- drawn-source-keys
  "Function from namespace id to the key drawing caches take for its page."
  [app snapshot]
  (let [source-keys (source-keys-of app snapshot)]
    (fn [namespace-id]
      (shown/drawn-source-key (get source-keys namespace-id) (get-in snapshot [:namespaces namespace-id])))))

(defn- source-lookup
  "Function from namespace id to its source in the shown snapshot when the
  text is here, as {:source-key :files}, or for a page with edited files
  in the working tree or shown as committed, {:source-key :lines} holding
  the text it draws."
  [app]
  (let [{:keys [snapshot sources buffers committed-view] :as state} @(:state app)
        source-keys (source-keys-of app snapshot)
        edited? (and (seq buffers) (= :working-tree (:id snapshot)))]
    (fn [namespace-id]
      (when-let [source-key (get source-keys namespace-id)]
        (let [files (get sources source-key)
              node (get-in snapshot [:namespaces namespace-id])]
          (or (when (and files (= namespace-id (:namespace-id committed-view)))
                (committed-source app committed-view node files buffers))
              (when edited?
                (editing-view/edited-source app namespace-id node files buffers))
              (when files
                (with-host-tokens state
                  (with-change-bases {:source-key (shown/drawn-source-key source-key node) :files files} node)
                  node))))))))

(defn- request-wanted-sources! [app now wanted-ids]
  (let [request-interval 150]
    (when (and (seq wanted-ids) (> (- now (:last-source-request @(:frame app) 0)) request-interval))
      (swap! (:frame app) assoc :last-source-request now)
      (dispatch! app [:need-sources wanted-ids]))))

;; Each frame

(defn- folder-cloud-presence!
  "Eases the folder clouds in while the arrangement gathers folders and
  out while it does not, returning how present they are this frame."
  [app shown? elapsed]
  (let [wanted (if shown? 1 0)
        current (:folder-presence @(:frame app) wanted)
        fade-rate 4
        presence (+ current (* (- wanted current) (- 1 (js/Math.exp (- (* fade-rate elapsed))))))]
    (swap! (:frame app) assoc :folder-presence presence)
    presence))

(defn- folder-members
  "Folders with their pages as drawn this frame. Moved or carried pages
  float outside their folder's cloud."
  [app]
  (let [{:keys [directory-visuals visuals carried]} @(:frame app)
        moved-ids (cond-> (into (set (keys (:moved-pages @(:state app)))) (windows-state/pinned-page-ids @(:state app)))
                    carried (conj (:id carried)))
        page-layer (:page-layer app)]
    (into {}
          (map (fn [[path {:keys [member-ids emphasis hue]}]]
                 [path {:emphasis emphasis
                        :hue hue
                        :members (keep (fn [id]
                                         (when-let [page-object (when-not (contains? moved-ids id)
                                                                  (pages/page-of page-layer id))]
                                           (when-let [position (:position page-object)]
                                             {:id id
                                              :position position
                                              :radius (scene/layout-radius (get-in visuals [id :geometry]))
                                              :presence (:appearance page-object)})))
                                       member-ids)}]))
          directory-visuals)))

(defn- edge-ends
  "Function from namespace id to where its page's edges start this frame,
  as {:position :radius :presence :color}, worked out once per page."
  [app display-mode]
  (let [found (volatile! {})]
    (fn [namespace-id]
      (if-let [[_ ends] (find @found namespace-id)]
        ends
        (let [ends (when-let [page-object (pages/page-of (:page-layer app) namespace-id)]
                     (when-let [position (when-not (:clip page-object) (:position page-object))]
                       (let [{:keys [width height]} (pages/shape page-object display-mode)]
                         {:position position
                          :radius (* 0.5 (min width height))
                          :presence (min 1 (* 1.4 (:opacity page-object 0)))
                          :color (:accent page-object)})))]
          (vswap! found assoc namespace-id ends)
          ends)))))

(defn- maybe-tick-playback! [app now]
  (let [state @(:state app)
        tick-interval 900]
    (when (and (:playing? state) (not (shown/awaiting-snapshot? state)))
      (let [due (:playback-due @(:frame app))]
        (cond
          (nil? due) (swap! (:frame app) assoc :playback-due (+ now tick-interval))
          (>= now due) (do (swap! (:frame app) assoc :playback-due nil)
                           (dispatch! app [:playback-tick])))))))

(defn- save-view-state!
  "Remembers the camera every few seconds when it has moved, so reopening
  the cloud returns to the same view."
  [app now]
  (let [save-interval 2500
        {:keys [last-view-save saved-view]} @(:frame app)]
    (when (> (- now (or last-view-save 0)) save-interval)
      (swap! (:frame app) assoc :last-view-save now)
      (when-let [save! (get-in app [:transport :save-view-state!])]
        (let [{:keys [^js spherical] :as controller} (:controller app)
              view {:target (navigation/target-position controller)
                    :distance (.-radius spherical)
                    :polar (.-phi spherical)
                    :azimuth (.-theta spherical)}]
          (when (not= view saved-view)
            (swap! (:frame app) assoc :saved-view view)
            (save! view)))))))

(defn- pages-in-view
  "Ids of the pages on screen and solid enough to read, the largest
  first."
  [app]
  (let [least-opacity 0.12]
    (->> (pages/all-pages (:page-layer app))
         (filter (fn [{:keys [on-screen? opacity leaving?]}]
                   (and on-screen? (not leaving?) (> (or opacity 0) least-opacity))))
         (sort-by (comp - #(or % 0) :half-height-pixels))
         (map :id))))

(defn- report-focus!
  "Tells the host what the person is looking at, about once a second
  while it changes, for agents asking about the person's view."
  [app now]
  (let [report-interval 1000
        {:keys [last-focus-report reported-focus]} @(:frame app)]
    (when (> (- now (or last-focus-report 0)) report-interval)
      (swap! (:frame app) assoc :last-focus-report now)
      (let [state @(:state app)]
        (when (:snapshot state)
          (let [current (focus/report state (pages-in-view app))]
            (when (not= current reported-focus)
              (swap! (:frame app) assoc :reported-focus current)
              ((get-in app [:transport :send!]) (protocol/message :view/focus current)))))))))

(defn- leak-dive! [app now]
  (let [{:keys [pressure last-push]} (:dive @(:frame app))]
    (when (pos? (or pressure 0))
      (swap! (:frame app) update :dive assoc
             :pressure (zoom/leak-dive pressure (/ (- now (or last-push now)) 1000))
             :last-push now))))

(defn- advance-clock!
  "Advances the clock and the light, returning {:elapsed :time :motion
  :night :ink :theme-key}. Reduced motion stops time and turns the light
  at once."
  [app now]
  (let [frame @(:frame app)
        state @(:state app)
        longest-step 0.1
        elapsed (min longest-step (/ (- now (or (:last-time frame) now)) 1000))
        motion (if (:reduced-motion? frame) 0 1)
        clock (+ (:time frame 0) (* elapsed motion))
        target-night (sky-state/night-amount (:light (display-settings/shown-environment state)) (:theme-kind state) (local-hour))
        night (if (:reduced-motion? frame) target-night (sky-state/approach (:night frame) target-night elapsed))
        ink (sky-state/ink-amount night)
        theme-key (palette/theme-key ink)]
    (swap! (:frame app) assoc :last-time now :time clock :night night)
    (when (not= theme-key (:theme-key frame))
      (swap! (:frame app) assoc :theme-key theme-key)
      (hud/apply-theme! (:hud app) theme-key))
    {:elapsed elapsed :time clock :motion motion :night night :ink ink :theme-key theme-key}))

(defn- draw-pages!
  "Places, fades, and draws every page, and asks the host for the source
  text that pages want. A frame drawn at rest spends longer drawing text
  and minimaps, since fewer frames come then."
  [app now {:keys [elapsed motion ink theme-key] clock :time}]
  (let [state @(:state app)
        moving-build-milliseconds 4
        resting-build-milliseconds 40
        {:keys [forward right up]} (camera/basis app)
        wanted-ids (pages/update-pages! (:page-layer app)
                                        {:camera (:camera app)
                                         :forward forward
                                         :right right
                                         :up up
                                         :positions (placement/targets app)
                                         :offset-of (flights/offset-function app)
                                         :carried-id (get-in @(:frame app) [:carried :id])
                                         :viewport (camera/viewport app)
                                         :field-of-view navigation/field-of-view
                                         :ink ink
                                         :time clock
                                         :elapsed elapsed
                                         :motion motion
                                         :theme-name theme-key
                                         :display-mode (:display-mode state)
                                         :editor-font (camera/editor-font state)
                                         :code-colors (display-settings/shown-code-colors state)
                                         :device-pixel-ratio (.getPixelRatio ^js (:renderer app))
                                         :source-of (source-lookup app)
                                         :source-key-of (drawn-source-keys app (:snapshot state))
                                         :build-budget (if (:resting? @(:frame app))
                                                         resting-build-milliseconds
                                                         moving-build-milliseconds)
                                         :hovered-id (:hovered-id state)
                                         :focus-distance (navigation/distance (:controller app))
                                         :lift-depth (flights/lift-depth app)
                                         :lifted-ids (flights/lifted-ids app)
                                         :examined-id (:examined-id @(:frame app))
                                         :pinned (grid/pinned-pages app)
                                         :grid-area (:grid-area @(:frame app))})]
    (request-wanted-sources! app now wanted-ids)))

(defn- draw-folder-clouds!
  "Gathers each folder's pages in a cloud while the arrangement keeps
  folders together, and remembers where the clouds fall on screen."
  [app {:keys [elapsed motion night] clock :time}]
  (let [{:keys [arrangement active-layers layer-registry tint-clouds?] :as state} @(:state app)
        folder-clouds? (arrangement/shows-folder-clouds? arrangement)
        presence (folder-cloud-presence! app folder-clouds? elapsed)
        least-presence 0.01
        extents (folders/update-folders! (:folder-layer app)
                                         {:folders (if (> presence least-presence) (folder-members app) {})
                                          :tint (when-not (layers/colored-alone? layer-registry active-layers)
                                                  (layers/cloud-tint active-layers tint-clouds?))
                                          :presence presence
                                          :night night
                                          :time clock
                                          :motion motion
                                          :look (:folders (display-settings/shown-environment state))})]
    (swap! (:frame app) assoc :folder-screens (if folder-clouds? (overlay/folder-screens app extents) {}))))

(defn- draw-edges-and-backdrop!
  "Moves the dependency edges with their pages and turns the backdrop with
  the camera."
  [app {:keys [elapsed motion night ink] clock :time}]
  (let [{:keys [width height]} (camera/viewport app)
        ^js camera (:camera app)
        pixel-ratio (.getPixelRatio ^js (:renderer app))]
    (edges/update-edges! (:edge-layer app)
                         {:ends-of (edge-ends app (:display-mode @(:state app)))
                          :ink ink
                          :camera camera
                          :viewport-width width
                          :viewport-height height
                          :pixel-ratio pixel-ratio
                          :time clock
                          :motion motion
                          :pages-version (pages/version (:page-layer app))})
    (backdrop/update-backdrop! (:backdrop app) camera (display-settings/shown-environment @(:state app))
                               {:time clock :night night :dusk (sky-state/dusk-amount night) :motion motion
                                :elapsed elapsed :viewport-height height :pixel-ratio pixel-ratio})))

(defn- update-editing!
  "Draws the caret and the selection on the page being edited and keeps
  the keyboard's text area beside the caret."
  [app now theme-key]
  (let [{:keys [editing buffers]} @(:state app)
        buffer (get buffers (:path editing))
        page-object (when editing (pages/page-of (:page-layer app) (:namespace-id editing)))]
    (editing-view/update-caret! (:caret-layer app)
                                {:page-object page-object
                                 :buffer buffer
                                 :token-lines (when buffer (editing-view/buffer-token-lines app buffer))
                                 :theme-name theme-key
                                 :code-colors (display-settings/shown-code-colors @(:state app))
                                 :focused? (typing/focused? (:input app))
                                 :since-change (- now (:caret-changed-at @(:frame app) 0))
                                 :viewport (camera/viewport app)})
    (when-let [point (and page-object buffer (editing-view/caret-screen-point page-object buffer))]
      (typing/place! (:input app) point (:pixels-per-unit page-object)))))

(defn- update-overlay!
  "Refreshes what floats over the scene: the hovered thing, the inspect
  key's lights, labels, the caret, evaluation results, where agents work,
  the definition preview, the tooltip, and the dive ring."
  [app now theme-key]
  (when (or (navigation/flying? (:controller app)) (placement/spacing-moving? app))
    (swap! (:frame app) assoc-in [:pointer :moved?] true))
  (overlay/refresh-hover! app)
  (inspect-view/release! app)
  (labels/update-labels! (:labels app) (overlay/label-candidates app))
  (update-editing! app now theme-key)
  (let [{:keys [editing buffers] find-session :find} @(:state app)]
    (find-view/update! (:find-layer app) {:page-object (when editing (pages/page-of (:page-layer app) (:namespace-id editing)))
                                          :buffer (get buffers (:path editing))
                                          :find find-session
                                          :theme-name theme-key
                                          :viewport (camera/viewport app)}))
  (inspect-view/update! (:inspect-layer app) app theme-key)
  (problems/update-marks! (:problem-layer app) (:page-layer app) @(:state app) theme-key)
  (results/update-tags! (:results app) (:page-layer app) @(:state app))
  (presence-view/update! (:presence app) (:page-layer app) @(:state app) theme-key)
  (let [{:keys [editing menu] :as state} @(:state app)
        {:keys [pointer dive]} @(:frame app)]
    (hud/update-pointer-overlays! (:hud app) {:pointer [(:x pointer 0) (:y pointer 0)]
                                              :hover (overlay/shown-hover app now)
                                              :dive-pressure (:pressure dive 0)
                                              :editing? (some? editing)
                                              :menu-open? (some? menu)
                                              :inspecting? (inspect-view/inspecting? app)
                                              :state state
                                              :theme-name theme-key
                                              :code-colors (display-settings/shown-code-colors state)})))

(defn- render!
  "Draws the backdrop and the cloud, then each grid cell over them, then
  the windows below the canvas."
  [app]
  (let [^js renderer (:renderer app)
        {backdrop-scene :scene backdrop-camera :camera} (:backdrop app)]
    (grid/assign-layers! app)
    (.setClearColor renderer 0x000000 1)
    (.clear renderer)
    (.render renderer backdrop-scene backdrop-camera)
    (.render renderer (:scene app) (:camera app))
    (grid/render-cells! app)
    (windows/render! (:windows app) app)))

(defn- draw-frame! [app now]
  (let [clock (advance-clock! app now)]
    (placement/advance! app (:elapsed clock))
    (flights/first-framing! app)
    (navigation/update! (:controller app) (:elapsed clock))
    (grid/layout! (:grid app) app @(:state app))
    (sessions/sync! (:sessions app) app @(:state app))
    (draw-pages! app now clock)
    (windows/update-windows! (:windows app) app @(:state app) now)
    (draw-folder-clouds! app clock)
    (draw-edges-and-backdrop! app clock)
    (leak-dive! app now)
    (flights/frame-when-settled! app)
    (flights/advance-arrival! app now)
    (flights/advance-waiting-flight! app)
    (maybe-tick-playback! app now)
    (update-overlay! app now (:theme-key clock))
    (save-view-state! app now)
    (report-focus! app now)
    (render! app)))

(defn- report-frame-error!
  "Logs a failed frame to the console, and to the host once per distinct
  message."
  [app error]
  (let [message (str "A frame of the cloud failed: " (or (.-message error) error))]
    (js/console.error error)
    (when-not (contains? (:reported-errors @(:frame app)) message)
      (swap! (:frame app) update :reported-errors (fnil conj #{}) message)
      ((get-in app [:transport :send!]) (protocol/message :view/log {:message message})))))

(defn- moving?
  "True while anything the next frame shows moves: the pointer, a drag or
  carry, a selection, a flight, pages moving, fading, or drawing their text,
  or the layout settling."
  [app]
  (let [{:keys [pointer drag carried selecting arrival waiting-flight]} @(:frame app)]
    (boolean (or (:moved? pointer) drag carried selecting arrival waiting-flight
                 (pages/changed? (:page-layer app))
                 (navigation/flying? (:controller app))
                 (not (placement/settled? app))
                 (placement/spacing-moving? app)))))

(defn- camera-moved!
  "True when the camera stands, looks, or sees differently than at the last
  frame, which keeps the frames coming while it glides to rest."
  [app]
  (let [^js camera (:camera app)
        {:keys [^js seen-world ^js seen-projection]} @(:frame app)
        moved? (not (and seen-world
                         (.equals seen-world (.-matrixWorld camera))
                         (.equals seen-projection (.-projectionMatrix camera))))]
    (when moved?
      (swap! (:frame app) assoc
             :seen-world (.clone (.-matrixWorld camera))
             :seen-projection (.clone (.-projectionMatrix camera))))
    moved?))

(defn- resting?
  "True when frames cost enough to spare, nothing moves, and nothing the
  cloud draws changed for a moment."
  [app now]
  (let [{:keys [busy-until frame-cost] :or {busy-until 0 frame-cost 0}} @(:frame app)
        costly-milliseconds 6]
    (and (> frame-cost costly-milliseconds) (> now busy-until) (not (moving? app)))))

(defn- frame-due?
  "True when a frame is due: at the environment's rate, or for a large
  resting cloud only so often that drawing takes a fifth of the time, yet at
  least once a second, and a third of the time while minimaps wait."
  [app now resting]
  (let [{:keys [drawn-at frame-cost] :or {drawn-at 0 frame-cost 0}} @(:frame app)
        ;; A frame arriving this much early still counts, so a 30 frame
        ;; limit on a 60 Hz display draws every second frame.
        early-milliseconds 4
        drawing-share 0.2
        building-share 0.35
        longest-wait-milliseconds 1000
        environment-wait (if-let [frames-per-second (:frames-per-second (display-settings/shown-environment @(:state app)))]
                           (- (/ 1000 frames-per-second) early-milliseconds)
                           0)
        resting-wait (if resting
                       (min longest-wait-milliseconds
                            (/ frame-cost (if (pages/building? (:page-layer app)) building-share drawing-share)))
                       0)]
    (>= (- now drawn-at) (max environment-wait resting-wait))))

(defn- frame!
  "Draws one frame when one is due and asks for the next, even when this
  one failed, so one bad frame never stops the cloud. What the frame cost
  sets how often a still cloud draws."
  [app now]
  (let [resting (resting? app now)]
    (when (frame-due? app now resting)
      (swap! (:frame app) assoc :drawn-at now :resting? resting)
      (let [started (js/performance.now)
            ;; How much the latest frame counts against those before it.
            latest-weight 0.25]
        (try
          (draw-frame! app now)
          (when (camera-moved! app)
            (keep-drawing! app))
          (catch :default error
            (report-frame-error! app error)))
        (swap! (:frame app) update :frame-cost
               (fn [cost] (+ (* (- 1 latest-weight) (or cost 0)) (* latest-weight (- (js/performance.now) started))))))))
  (js/requestAnimationFrame #(frame! app %)))

;; Starting

(defn- resize! [app]
  (let [^js container (:container app)
        width (max 1 (.-clientWidth container))
        height (max 1 (.-clientHeight container))
        ^js camera (:camera app)
        sharpest-pixel-ratio 2]
    (.setPixelRatio ^js (:renderer app) (min sharpest-pixel-ratio (or js/window.devicePixelRatio 1)))
    (.setSize ^js (:renderer app) width height false)
    (set! (.-aspect camera) (/ width height))
    (.updateProjectionMatrix camera)
    (swap! (:frame app) assoc :viewport {:width width :height height})))

(defn- restore-view! [app view-state]
  (when-let [{:keys [target distance polar azimuth]} view-state]
    (let [{:keys [^js spherical] :as controller} (:controller app)]
      (navigation/jump-to! controller target distance)
      (set! (.-phi spherical) polar)
      (set! (.-theta spherical) azimuth)
      (swap! (:frame app) assoc :restored-view? true :saved-view view-state))))

(defn- measure-editor-font!
  "Measures the editor font's character width once the font is ready, and
  relays out the pages when it changed."
  [app]
  (let [width (text/character-width (camera/editor-font @(:state app)))]
    (when (not= width (:character-width @(:frame app)))
      (swap! (:frame app) assoc :character-width width)
      (let [state @(:state app)]
        (sync-view! app state state)))))

(defn- settle-sky!
  "Shows the sky that the host's first settings ask for at once, with no
  easing from the sky shown before they arrived."
  [app]
  (let [state @(:state app)
        night (sky-state/night-amount (:light (display-settings/shown-environment state)) (:theme-kind state) (local-hour))
        theme-key (palette/theme-key (sky-state/ink-amount night))]
    (swap! (:frame app) assoc :night night :theme-key theme-key :sky-settled? true)
    (hud/apply-theme! (:hud app) theme-key)))

(defn- on-host-message!
  "Takes a host message into the view's state, learning the init's languages
  first. A terminal's output goes straight to its terminal, so a busy
  program costs the cloud nothing."
  [app message]
  (when (= :host/init (:type message))
    (catalog/learn-editor-languages! (:editor-languages message)))
  (if (= :host/pty-output (:type message))
    (sessions/write! (:sessions app) message)
    (dispatch! app [:host message]))
  (when (= :host/init (:type message))
    (when-not (:sky-settled? @(:frame app))
      (settle-sky! app))
    (let [{:keys [size family]} (camera/editor-font @(:state app))
          measure! #(measure-editor-font! app)]
      (-> (.load (.-fonts js/document) (str size "px " (text/code-font-family family)))
          (.then measure! measure!)))))

(defn- first-guess-night
  "Night amount to show before the host says anything. VS Code marks a
  webview's body with the kind of the editor's theme."
  []
  (if (some-> js/document .-body .-classList (.contains "vscode-light")) 0.0 1.0))

(defn- create-renderer
  "A WebGL renderer drawing into `container`, clearing only when told, since
  the sky, cloud, and grid cells draw in passes. Its canvas has alpha, so
  windows below show through its holes."
  [^js container]
  (let [^js renderer (three/WebGLRenderer. #js {:antialias true :alpha true :powerPreference "high-performance"})]
    (set! (.-autoClear renderer) false)
    (set! (.-outputColorSpace renderer) three/SRGBColorSpace)
    (set! (.-tabIndex (.-domElement renderer)) 0)
    (.appendChild container (.-domElement renderer))
    renderer))

(defn- initial-frame
  "What the frame loop knows before the first frame, showing the sky for
  `night`."
  [night]
  {:night night
   :theme-key (palette/theme-key (sky-state/ink-amount night))
   :character-width 0.5
   :lifts {}
   :pointer {:x 0 :y 0 :ndc-x 0 :ndc-y 0 :inside? false :moved? false}
   :dive {:pressure 0}
   :reduced-motion? (reduced-motion?)})

(defn- start-frames!
  "Starts the frame loop once the labels' font has loaded, or failed to,
  so the first labels are measured in the right font."
  [app]
  (let [begin! #(js/requestAnimationFrame (fn [now] (frame! app now)))]
    (-> (.load (.-fonts js/document) (str "700 16px " text/label-font-family))
        (.then begin! begin!))))

(defn start!
  "Starts the cloud view in `container`, talking to the host through
  `transport`. Returns the app map."
  [^js container transport]
  (let [renderer (create-renderer container)
        near-plane 0.5
        far-plane 2000000
        ^js camera (three/PerspectiveCamera. navigation/field-of-view 1 near-plane far-plane)
        ^js scene (three/Scene.)
        app-holder (atom nil)
        dispatch-to-app! (fn [event] (dispatch! @app-holder event))
        hud-instance (hud/create-hud container dispatch-to-app!)
        window-layer (windows/create-layer container scene (.-domElement ^js renderer) dispatch-to-app!)
        label-layer (labels/create-labels (:root hud-instance))
        frame (initial-frame (first-guess-night))
        app {:container container
             :transport transport
             :renderer renderer
             :camera camera
             :scene scene
             :dispatch! dispatch-to-app!
             :backdrop (backdrop/create-backdrop)
             :folder-layer (folders/create-layer scene)
             :edge-layer (edges/create-layer scene)
             :page-layer (pages/create-layer scene)
             :labels label-layer
             :results (results/create-layer (:root label-layer))
             :presence (presence-view/create-layer (:root label-layer) dispatch-to-app!)
             :caret-layer (editing-view/create-layer)
             :inspect-layer (inspect-view/create-layer)
             :find-layer (find-view/create-layer)
             :problem-layer (problems/create-layer)
             :input (typing/create-input container dispatch-to-app!
                                         #(let [{:keys [editing buffers]} @(:state @app-holder)]
                                            (get buffers (:path editing))))
             :controller (navigation/create-controller camera)
             :hud hud-instance
             :grid (grid/create-grid (:root hud-instance) dispatch-to-app!)
             :sessions (sessions/create-layer dispatch-to-app! (:send! transport))
             :windows window-layer
             :state (atom ui-state/initial-state)
             :frame (atom frame)}]
    (reset! app-holder app)
    (reset! (:app window-layer) app)
    (hud/apply-theme! hud-instance (:theme-key frame))
    (resize! app)
    (.observe (js/ResizeObserver. #(resize! app)) container)
    (gestures/attach! app)
    (restore-view! app (:view-state transport))
    ((:subscribe! transport) #(on-host-message! app %))
    (hud/update-hud! hud-instance @(:state app))
    (start-frames! app)
    (dispatch! app [:ready])
    app))
