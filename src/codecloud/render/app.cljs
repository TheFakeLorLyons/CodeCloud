(ns codecloud.render.app
  "The cloud view: its state, three.js scene, overlay, input, and frame
  loop. The transport gives :send!, :subscribe!, :view-state, and
  :save-view-state!."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.easing :as easing]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.focus :as focus]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.palette :as palette]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.side-by-side :as side-by-side]
            [codecloud.presentation.sky-state :as sky-state]
            [codecloud.presentation.slide :as slide]
            [codecloud.presentation.slide-view :as slide-view]
            [codecloud.presentation.switches :as switches]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.presentation.ui-state :as ui-state]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.presentation.zoom :as zoom]
            [codecloud.protocol :as protocol]
            [codecloud.render.backdrop :as backdrop]
            [codecloud.render.board :as board]
            [codecloud.render.board-gestures :as board-gestures]
            [codecloud.render.camera :as camera]
            [codecloud.render.cloud-on-slide :as cloud-on-slide]
            [codecloud.render.dom :as dom]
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
            [codecloud.render.models :as models]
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
  "State the cloud itself doesn't draw, such as a shell's output."
  (into #{:repl :assistant :status :notices :agents :commits :history-status :open-panes :totals-open?
          :title-summary-hidden? :inspector-minimized? :inspector-hidden? :named-views :open-folders :menu
          :legend-open? :chord :ignored-open? :ignored-listing :open-ignored-folders :windows-menu-open? :requested-sources
          :jump-trail :preview :tours}
        (keys switches/views-sections)))

(defn- cloud-touched? [before after]
  (not (every? (fn [[state-key value]]
                 (or (contains? overlay-only-keys state-key) (identical? value (get before state-key))))
               after)))

(defn- keep-drawing!
  "At the display's full rate for a moment, after anything the viewer sees change."
  [app]
  (let [linger-milliseconds 500]
    (swap! (:frame app) assoc :busy-until (+ (js/performance.now) linger-milliseconds))))

(defn- editing-moved? [before after]
  (let [before-buffer (shown/edited-buffer before)
        after-buffer (shown/edited-buffer after)]
    (and after-buffer
         (or (not= (:editing before) (:editing after))
             (not (identical? (:lines before-buffer) (:lines after-buffer)))
             (not= (:caret before-buffer) (:caret after-buffer))
             (not= (:anchor before-buffer) (:anchor after-buffer))))))

(defn- buffer-lines
  "Stays equal while only the caret moves."
  [state]
  (reduce-kv (fn [by-path path buffer] (assoc by-path path (:lines buffer))) {} (:buffers state)))

(defn- side-by-side-pages
  "{id page}, each kept until its text or shape changes. While new text is
  on its way the page keeps its shape without its :source-key, so the text
  is asked for."
  [{:keys [frame]} state compared visuals character-width pinned-ids]
  (let [kept (:side-by-side-pages @frame)]
    (into {}
          (keep (fn [[namespace-id {:keys [own-side versions text-here?]}]]
                  (let [column-pairs (if (contains? pinned-ids namespace-id)
                                       1
                                       (get-in visuals [namespace-id :geometry :columns]))
                        inputs [own-side versions column-pairs character-width]
                        earlier (get kept namespace-id)]
                    (cond
                      (nil? column-pairs) nil
                      (= inputs (:inputs earlier)) [namespace-id earlier]
                      text-here?
                      (let [build-number (:committed-builds (swap! frame update :committed-builds (fnil inc 0)))
                            files (committed-view/both-versions state namespace-id)]
                        [namespace-id (assoc (side-by-side/page files own-side column-pairs character-width)
                                             :inputs inputs
                                             :source-key [:side-by-side namespace-id build-number])])
                      earlier [namespace-id (dissoc earlier :source-key :inputs)]))))
          compared)))

(defn- sync-cloud!
  "Rebuilds page bases only when what shows or how changes. While a file is
  edited, a new snapshot leaves the layout still."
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
        compared (committed-view/compared after)
        compared-changed? (not= (:compared @frame) compared)
        committed-changed? (or compared-changed? (not= (:committed-view before) committed-view))]
    (when committed-changed?
      ;; The page's new shape changed what is under the pointer.
      (swap! frame assoc-in [:pointer :moved?] true))
    (when (and (or look-changed? buffers-changed? pinned-changed? committed-changed?) shown)
      (let [previous-visuals (:visuals @frame)
            visible-ids (:visible-ids after)
            bases (if layout-changed?
                    (cond-> (scene/page-bases shown (:arrangement after) visible-ids character-width (:bases @frame))
                      (pairing/pairs? (:arrangement after) (:header-mode after)) pairing/paired)
                    (:bases @frame))
            edge-bases (if layout-changed? (scene/edge-bases shown visible-ids) (:edge-bases @frame))
            plain-visuals (if look-changed?
                            (scene/page-visuals shown after bases)
                            (:plain-visuals @frame))
            own-shapes (scene/shaped-by-buffers plain-visuals after character-width)
            side-by-side (when compared (side-by-side-pages app after compared own-shapes character-width pinned-ids))
            visuals (cond-> own-shapes
                      committed-view (scene/shaped-as-committed committed-view character-width)
                      side-by-side (scene/shaped-side-by-side side-by-side)
                      (or (seq (:buffers after)) committed-view side-by-side) pairing/reshaped
                      (seq pinned-ids) (scene/pinned-shapes (remove #(contains? side-by-side %) pinned-ids) character-width))
            held? (and (:editing after) shown-changed? (not width-changed?) (not arrangement-changed?)
                       (not pairing-changed?) (= visible-ids (:placed-ids @frame)))
            ;; The cloud makes no room for old code, so a toggle moves nothing.
            placed-visuals (into visuals (select-keys own-shapes (keys side-by-side)))
            place! (fn [rebuild]
                     (placement/sync! app {:visuals placed-visuals
                                           :previous-visuals previous-visuals
                                           :snapshot shown
                                           :edge-bases edge-bases
                                           :arrangement-key (:arrangement after)
                                           :rebuild rebuild})
                     (swap! frame assoc :placed-ids visible-ids :placement-held? false))]
        (swap! frame assoc
               :bases bases
               :edge-bases edge-bases
               :plain-visuals plain-visuals
               :visuals visuals
               :compared compared
               :side-by-side-pages side-by-side
               :visuals-character-width character-width)
        (when look-changed?
          (swap! frame assoc :directory-visuals (scene/directory-visuals plain-visuals (:cloud-name after))))
        (cond
          held? (swap! frame assoc :placement-held? true)
          layout-changed? (place! (cond (or width-changed? pairing-changed?) :always
                                        shown-changed? :new-snapshot))
          (and (:placement-held? @frame) (not (:editing after))) (place! :new-snapshot))
        (pages/sync-pages! (:page-layer app) visuals)
        (when look-changed?
          (edges/sync-edges! (:edge-layer app) (scene/edge-visuals shown after edge-bases)))))))

(defn- sync-view!
  "The cloud waits while a tour's board covers it, or while a slide is typed
  in."
  [app before after]
  (let [frame (:frame app)]
    (if (or (board/covers-cloud? app) (and (tour-state/touring? after) (:editing after)))
      (swap! frame update :cloud-waits-since #(or % before))
      (let [cloud-before (:cloud-waits-since @frame before)]
        (swap! frame dissoc :cloud-waits-since)
        (sync-cloud! app (slide-view/as-seen cloud-before) (slide-view/as-seen after))))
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

(defn- dispatch!
  "Handles an event, updates the view, and runs the effects."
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
    ;; A flight counts as the viewer's own move, so an earlier refit never
    ;; pulls the camera away.
    (swap! (:frame app) assoc :user-moved? true :last-interaction (js/performance.now)))
  (case effect-kind
    :send ((get-in app [:transport :send!]) payload)
    :lift (flights/lift-page! app payload)
    :lift-beside (flights/lift-beside! app payload)
    :set-down (flights/set-down! app :page)
    :lift-folder (flights/lift-folder! app payload)
    :set-down-folder (flights/set-down! app :folder)
    :fly-to (flights/fly-to-page! app payload)
    :fly-to-line (let [following? (= :following (:framing payload))
                       ;; Following an agent keeps more of the page in view
                       ;; than a flight the viewer asked for.
                       reading-share (if following? 0.6 0.85)]
                   ;; An agent reading a file whole is followed to the whole
                   ;; page.
                   (if (and following? (:whole? payload))
                     (flights/fly-to-page! app (:namespace-id payload))
                     (flights/fly-to-line! app payload reading-share 1.1)))
    ;; Framed as the jump itself framed its definition.
    :return-to (flights/return-to! app payload 0.85 1.1)
    :fly-to-view (flights/fly-to-view! app payload 1.1)
    :look-as-slide (cloud-on-slide/hand-over! app)
    :note-departure (dispatch! app [:departed {:from (gestures/departure app) :to payload}])
    :note-return (dispatch! app [:departed {:from payload :to (gestures/departure app)}])
    ;; The board scrolls to the caret by itself.
    :reveal-line (when-not (tour-state/touring? @(:state app))
                   (flights/reveal-line! app payload))
    :keep-in-view (flights/keep-in-view! app payload)
    :focus-find (hud/focus-find! (:hud app) payload)
    :begin-wish (hud/begin-wish! (:hud app) payload)
    :focus-editor (typing/focus! (:input app))
    :frame-all (do (flights/set-down-everything! app)
                   (flights/frame-everything! app 1.0))
    :frame-directory (flights/frame-directory! app payload)
    :fly-to-window (if (windows-state/model? (windows-state/window-of @(:state app) payload))
                     (models/fly-to! (:models app) app payload)
                     (windows/fly-to! (:windows app) app payload))
    :frame-with-next-model (models/frame-with-next! (:models app))
    :refit (flights/refit-later! app)
    :arrive (flights/arrive! app payload)
    :return-from-dive (flights/return-from-dive! app)
    :later (js/setTimeout #(dispatch! app (:event payload)) (:milliseconds payload))
    :clear-terminal (sessions/clear! (:sessions app) payload)
    :paste-in-terminal (sessions/paste! (:sessions app) payload)
    nil))

;; Source text

(defn- source-keys-of
  "{:source-keys :drawn-keys}, kept until the snapshot or the layers change."
  [app {:keys [snapshot active-layers] :as state}]
  (let [{kept-for :snapshot kept-layers :active-layers :as kept} (:source-keys @(:frame app))]
    (if (and (identical? kept-for snapshot) (= kept-layers active-layers))
      kept
      (let [source-keys (into {}
                              (map (fn [namespace-id] [namespace-id (file-texts/source-key snapshot namespace-id)]))
                              (keys (:namespaces snapshot)))
            computed {:snapshot snapshot
                      :active-layers active-layers
                      :source-keys source-keys
                      :drawn-keys (into {}
                                        (map (fn [[namespace-id node]]
                                               [namespace-id (shown/drawn-source-key (get source-keys namespace-id)
                                                                                     (shown/drawn-node state node))]))
                                        (:namespaces snapshot))}]
        (swap! (:frame app) assoc :source-keys computed)
        computed))))

(defn- with-host-tokens
  "Adds the tokens from VS Code's grammar and language features."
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
  "Adds the committed text, to mark changed lines."
  [source node]
  (let [base-texts (into {} (keep (fn [{:keys [path base-text]}] (when base-text [path base-text]))) (:files node))]
    (cond-> source
      (seq base-texts) (update :files (partial mapv (fn [{:keys [path] :as file}]
                                                     (if-let [base-text (get base-texts path)]
                                                       (assoc file :base-text base-text)
                                                       file)))))))

(defn- committed-source
  "Both versions use the built-in lexicons, so they color alike."
  [{:keys [frame]} committed-view node files buffers]
  (let [inputs (into [committed-view files] (map #(get-in buffers [(:path %) :lines])) (:files node))
        {cached-inputs :inputs cached-source :source} (:committed-source @frame)]
    (if (collections/same-values? inputs cached-inputs)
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

(defn- source-lookup
  "(fn [namespace-id]) giving {:source-key :files}, or {:source-key :lines}
  for a page being edited, shown as committed, or side by side."
  [app]
  (let [{:keys [snapshot sources buffers committed-view] :as state} @(:state app)
        {:keys [source-keys]} (source-keys-of app state)
        {:keys [side-by-side-pages]} @(:frame app)
        edited? (and (seq buffers) (= :working-tree (:id snapshot)))]
    (fn [namespace-id]
      (when-let [source-key (get source-keys namespace-id)]
        (let [files (get sources source-key)
              node (get-in snapshot [:namespaces namespace-id])
              drawn-node (shown/drawn-node state node)]
          (if-let [side-by-side (get side-by-side-pages namespace-id)]
            (when (:source-key side-by-side) side-by-side)
            (or (when (and files (= namespace-id (:namespace-id committed-view)))
                  (committed-source app committed-view node files buffers))
                (when edited?
                  (editing-view/edited-source app namespace-id drawn-node files buffers))
                (when files
                  (with-host-tokens state
                    (with-change-bases {:source-key (shown/drawn-source-key source-key drawn-node) :files files} drawn-node)
                    node)))))))))

(defn- drawn-key-lookup
  "(fn [namespace-id]) giving the key of the source a page draws."
  [app state]
  (let [{:keys [drawn-keys]} (source-keys-of app state)
        {:keys [side-by-side-pages]} @(:frame app)]
    (if (seq side-by-side-pages)
      (fn [namespace-id]
        (or (get-in side-by-side-pages [namespace-id :source-key]) (get drawn-keys namespace-id)))
      (or drawn-keys {}))))

(defn- request-wanted-sources! [app now wanted-ids]
  (let [request-interval 150]
    (when (and (seq wanted-ids) (> (- now (:last-source-request @(:frame app) 0)) request-interval))
      (swap! (:frame app) assoc :last-source-request now)
      ;; The app's own, since a slide's view of the cloud has a state apart.
      ((:dispatch! app) [:need-sources wanted-ids]))))

;; Each frame

(defn- folder-cloud-presence!
  "Eased from 0 to 1 as the arrangement gathers folders."
  [app shown? elapsed]
  (let [wanted (if shown? 1 0)
        current (:folder-presence @(:frame app) wanted)
        fade-rate 4
        presence (easing/approach current wanted fade-rate elapsed)]
    (swap! (:frame app) assoc :folder-presence presence)
    presence))

(defn- ids-outside-folders
  "Moved, pinned, and carried pages, and one beside a model, which their
  cloud would hide."
  [app]
  (let [state @(:state app)
        {:keys [carried lifts]} @(:frame app)
        {:keys [id beside-model?]} (:page lifts)]
    (cond-> (into (set (keys (:moved-pages state))) (windows-state/pinned-page-ids state))
      carried (conj (:id carried))
      beside-model? (conj id))))

(defn- folder-members [app outside-ids]
  (let [{:keys [directory-visuals visuals]} @(:frame app)
        page-layer (:page-layer app)]
    (into {}
          (map (fn [[path {:keys [member-ids emphasis hue]}]]
                 [path {:emphasis emphasis
                        :hue hue
                        :members (keep (fn [id]
                                         (when-let [page-object (when-not (contains? outside-ids id)
                                                                  (pages/page-of page-layer id))]
                                           (when-let [place (:place page-object)]
                                             {:id id
                                              :position place
                                              :shift (:local-shift page-object)
                                              :radius (scene/layout-radius (get-in visuals [id :geometry]))
                                              :presence (:appearance page-object)})))
                                       member-ids)}]))
          directory-visuals)))

(defn- edge-ends
  "(fn [namespace-id]) giving {:position :shift :radius :presence :color}
  this frame."
  [app display-mode]
  (let [found (js/Map.)]
    (fn [namespace-id]
      (if (.has found namespace-id)
        (.get found namespace-id)
        (let [ends (when-let [page-object (pages/page-of (:page-layer app) namespace-id)]
                     (when-let [place (when-not (:clip page-object) (:place page-object))]
                       (let [{:keys [width height]} (pages/shape page-object display-mode)]
                         {:position place
                          :shift (:local-shift page-object)
                          :radius (* 0.5 (min width height))
                          :presence (min 1 (* 1.4 (:opacity page-object 0)))
                          :color (:accent page-object)})))]
          (.set found namespace-id ends)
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
  "Every few seconds while the camera moves, so reopening returns to the same view."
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
  "Largest first, and solid enough to read."
  [app]
  (let [least-opacity 0.12]
    (->> (pages/all-pages (:page-layer app))
         (filter (fn [{:keys [on-screen? opacity leaving?]}]
                   (and on-screen? (not leaving?) (> (or opacity 0) least-opacity))))
         (sort-by (comp - #(or % 0) :half-height-pixels))
         (map :id))))

(defn- report-focus!
  "For agents that ask. Once a second while it changes."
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
  "{:elapsed :time :motion :night :ink :theme-key}. Reduced motion stops
  time and turns the light at once."
  [app now]
  (let [frame @(:frame app)
        state @(:state app)
        longest-step 0.1
        turning-rate 2.5
        elapsed (min longest-step (/ (- now (or (:last-time frame) now)) 1000))
        motion (if (:reduced-motion? frame) 0 1)
        clock (+ (:time frame 0) (* elapsed motion))
        target-night (sky-state/night-amount (:light (display-settings/shown-environment state)) (:theme-kind state) (local-hour))
        night (if (:reduced-motion? frame) target-night (easing/approach (:night frame) target-night turning-rate elapsed))
        ink (sky-state/ink-amount night)
        theme-key (palette/theme-key ink)
        ;; Less than this is the hour passing.
        turning-amount 0.01]
    (swap! (:frame app) assoc :last-time now :time clock :night night)
    (when (> (abs (- target-night night)) turning-amount)
      (keep-drawing! app))
    (when (not= theme-key (:theme-key frame))
      (swap! (:frame app) assoc :theme-key theme-key)
      (hud/apply-theme! (:hud app) theme-key))
    {:elapsed elapsed :time clock :motion motion :night night :ink ink :theme-key theme-key}))

(defn- page-look
  "What pages are drawn with, in the cloud and on the board. A frame at
  rest spends longer on text and minimaps."
  [app {:keys [elapsed motion ink theme-key] clock :time}]
  (let [state @(:state app)
        moving-build-milliseconds 4
        resting-build-milliseconds 40]
    {:viewport (camera/viewport app)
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
     :build-budget (if (:resting? @(:frame app))
                     resting-build-milliseconds
                     moving-build-milliseconds)}))

(defn- in-hand
  "What the cloud's pages do for the viewer: those lifted, carried, read,
  or pinned in the grid."
  [app]
  {:offset-of (flights/offset-function app)
   :carried-id (get-in @(:frame app) [:carried :id])
   :lift-depth (flights/lift-depth app)
   :lifted-ids (flights/lifted-ids app)
   :examined-id (:examined-id @(:frame app))
   :pinned (grid/pinned-pages app)
   :grid-area (grid/shown-area app)})

(defn- where-they-belong
  "As `in-hand`, on a slide."
  [app]
  (let [{:keys [moved-pages]} @(:state app)]
    {:offset-of (fn [id _position] (get moved-pages id [0 0 0])) :lifted-ids #{} :pinned {}}))

(defn- draw-pages!
  "`held` is as `in-hand` has it. Also asks for the source text pages want."
  [app now clock held]
  (let [state @(:state app)
        {:keys [forward right up]} (camera/basis app)
        wanted-ids (pages/update-pages! (:page-layer app)
                                        (merge (page-look app clock)
                                               held
                                               {:camera (:camera app)
                                                :forward forward
                                                :right right
                                                :up up
                                                :positions (placement/targets app)
                                                :source-of (source-lookup app)
                                                :source-key-of (drawn-key-lookup app state)
                                                :hovered-id (:hovered-id state)
                                                :focus-distance (navigation/distance (:controller app))}))]
    (request-wanted-sources! app now wanted-ids)))

(defn- draw-models! [app now clock]
  (when (models/update-models! (:models app) app clock now #((:dispatch! app) [:host {:type :host/notice :message %}]))
    (keep-drawing! app)))

(defn- draw-folder-clouds!
  "Remembers where they fall on screen."
  [app {:keys [elapsed motion night] clock :time}]
  (let [{:keys [arrangement active-layers layer-registry tint-clouds?] :as state} @(:state app)
        folder-clouds? (arrangement/shows-folder-clouds? arrangement)
        presence (folder-cloud-presence! app folder-clouds? elapsed)
        least-presence 0.01
        shown? (> presence least-presence)
        outside-ids (ids-outside-folders app)
        {:keys [directory-visuals visuals]} @(:frame app)
        extents (folders/update-folders! (:folder-layer app)
                                         {:folders-of #(if shown? (folder-members app outside-ids) {})
                                          :pages-key [directory-visuals visuals outside-ids (pages/placing (:page-layer app))]
                                          :tint (when-not (layers/colored-alone? layer-registry active-layers)
                                                  (layers/cloud-tint active-layers tint-clouds?))
                                          :presence presence
                                          :night night
                                          :time clock
                                          :motion motion
                                          :look (:folders (display-settings/shown-environment state))})]
    (swap! (:frame app) assoc :folder-screens (if folder-clouds? (overlay/folder-screens app extents) {}))))

(defn- draw-edges! [app {:keys [motion ink] clock :time}]
  (let [{:keys [width height]} (camera/viewport app)]
    (edges/update-edges! (:edge-layer app)
                         {:ends-of (edge-ends app (:display-mode @(:state app)))
                          :ink ink
                          :camera (:camera app)
                          :viewport-width width
                          :viewport-height height
                          :pixel-ratio (.getPixelRatio ^js (:renderer app))
                          :time clock
                          :motion motion
                          :pages-version (pages/version (:page-layer app))})))

(defn- draw-backdrop! [app {:keys [elapsed motion night] clock :time}]
  (backdrop/update-backdrop! (:backdrop app) (:camera app) (display-settings/shown-environment @(:state app))
                             {:time clock :night night :dusk (sky-state/dusk-amount night) :motion motion
                              :elapsed elapsed :viewport-height (camera/viewport-height app)
                              :pixel-ratio (.getPixelRatio ^js (:renderer app))}))

(defn- mark-code!
  "The caret, the matches found, lit names, problems, and results on the
  code that shows, `app` being the cloud's or `board/on-board`."
  [app now theme-key]
  (let [{:keys [editing] find-session :find :as state} @(:state app)
        viewport (camera/viewport app)
        buffer (shown/edited-buffer state)
        page-object (when buffer
                      (pages/page-with-lines (:page-layer app) (slide/edited-page-id state) (:proposed? editing)))]
    (editing-view/update-caret! (:caret-layer app)
                                {:page-object page-object
                                 :buffer buffer
                                 :token-lines (when buffer (editing-view/buffer-token-lines app buffer))
                                 :theme-name theme-key
                                 :code-colors (display-settings/shown-code-colors state)
                                 :focused? (typing/focused? (:input app))
                                 :since-change (- now (:caret-changed-at @(:frame app) 0))
                                 :viewport viewport})
    (when-let [point (editing-view/caret-screen-point page-object buffer)]
      (typing/place! (:input app) point (:pixels-per-unit page-object)))
    (find-view/update! (:find-layer app)
                       {:page-object page-object :buffer buffer :find find-session :theme-name theme-key :viewport viewport})
    (inspect-view/update! (:inspect-layer app) app theme-key)
    (problems/update-marks! (:problem-layer app) (:page-layer app) state theme-key)
    (results/update-tags! (:results app) (:page-layer app) state)))

(defn- show-at-pointer!
  "The tooltip for `hover`, and what the name under the pointer means."
  [app hover theme-key]
  (let [{:keys [editing menu] :as state} @(:state app)
        {:keys [pointer dive]} @(:frame app)]
    (hud/update-pointer-overlays! (:hud app) {:pointer [(:x pointer 0) (:y pointer 0)]
                                              :hover hover
                                              :dive-pressure (:pressure dive 0)
                                              :editing? (some? editing)
                                              :menu-open? (some? menu)
                                              :inspecting? (inspect-view/inspecting? app)
                                              :state state
                                              :theme-name theme-key
                                              :code-colors (display-settings/shown-code-colors state)})))

(defn- update-overlay!
  "During a tour the pointer, the caret, and the marks are the slide's."
  [app now theme-key]
  (let [touring? (tour-state/touring? @(:state app))]
    (when-not touring?
      (when (or (navigation/flying? (:controller app)) (placement/spacing-moving? app))
        (swap! (:frame app) assoc-in [:pointer :moved?] true))
      (overlay/refresh-hover! app)
      (inspect-view/release! app))
    (labels/update-labels! (:labels app) (overlay/label-candidates app))
    (presence-view/update! (:presence app) (:page-layer app) @(:state app) theme-key)
    (when-not touring?
      (mark-code! app now theme-key)
      (show-at-pointer! app (overlay/shown-hover app now) theme-key))))

(defn- update-slide-overlay! [app now theme-key]
  (board-gestures/refresh-hover! app)
  (inspect-view/release! app)
  (mark-code! (board/on-board app) now theme-key)
  (show-at-pointer! app (board-gestures/shown-hover app now) theme-key))

(defn- render-sky! [app]
  (let [^js renderer (:renderer app)
        {backdrop-scene :scene backdrop-camera :camera} (:backdrop app)]
    (.setClearColor renderer 0x000000 1)
    (.clear renderer)
    (.render renderer backdrop-scene backdrop-camera)))

(defn- render-sky-around-board!
  "All that shows of it. The sky takes longer to draw than the board."
  [app]
  (let [^js renderer (:renderer app)
        viewport-height (camera/viewport-height app)]
    (.setScissorTest renderer true)
    (doseq [{:keys [left top width height]} (board/surroundings app)]
      (.setScissor renderer left (- viewport-height top height) width height)
      (render-sky! app))
    (.setScissorTest renderer false)))

(defn- render-cloud!
  "Then the grid's cells over it, then the windows below the canvas."
  [app]
  (grid/assign-layers! app)
  (pages/draw-bodies! (:page-layer app) (windows/hole-depths (:windows app) app))
  (render-sky! app)
  (models/render! (:models app) app)
  (.render ^js (:renderer app) (:scene app) (:camera app))
  (grid/render-cells! app)
  (windows/render! (:windows app) app))

(defn- draw-cloud! [app now clock]
  (placement/advance! app (:elapsed clock))
  (flights/first-framing! app)
  (navigation/update! (:controller app) (:elapsed clock))
  (grid/layout! (:grid app) app @(:state app))
  (sessions/sync! (:sessions app) app @(:state app))
  (draw-pages! app now clock (in-hand app))
  (windows/update-windows! (:windows app) app @(:state app) now)
  (draw-models! app now clock)
  (when (models/framing-due? (:models app) app)
    (flights/frame-everything! app 1.6))
  (draw-folder-clouds! app clock)
  (draw-edges! app clock)
  (draw-backdrop! app clock)
  (leak-dive! app now)
  (flights/frame-when-settled! app)
  (flights/advance-arrival! app now)
  (flights/advance-waiting-flight! app)
  (flights/advance-line-to-keep! app)
  (maybe-tick-playback! app now)
  (update-overlay! app now (:theme-key clock))
  (save-view-state! app now)
  (render-cloud! app))

(defn- draw-slide-view!
  "The cloud on the slide at hand, when that shows it."
  [app now clock]
  (if-let [view-app (cloud-on-slide/on-view app)]
    (do (placement/advance! app (:elapsed clock))
        (cloud-on-slide/aim! view-app (:elapsed clock))
        (draw-pages! view-app now clock (where-they-belong view-app))
        (draw-models! view-app now clock)
        (draw-folder-clouds! view-app clock)
        (draw-edges! view-app clock)
        ;; The sky around the board has moved on by this frame already.
        (draw-backdrop! view-app (assoc clock :elapsed 0))
        ;; Over a model, the names of pages far behind it are in the way.
        (labels/update-labels! (:labels view-app) (when (:page-ids (:wanted view-app)) (overlay/label-candidates view-app)))
        (windows/put-away! (:windows app))
        (cloud-on-slide/render-in-place! view-app (camera/viewport app) #(render-cloud! view-app)))
    (cloud-on-slide/forget! app)))

(defn- draw-frame!
  "The cloud isn't drawn once the board stands in its place, but on a slide
  that shows it."
  [app now]
  (let [clock (advance-clock! app now)
        board-come (board/advance! app clock)]
    (if (< board-come 1)
      (draw-cloud! app now clock)
      (do (draw-backdrop! app clock)
          (render-sky-around-board! app)))
    (when (pos? board-come)
      (board/update! app (page-look app clock))
      (when (tour-state/touring? @(:state app))
        (update-slide-overlay! app now (:theme-key clock)))
      (board/render! app)
      (when (= 1 board-come)
        (draw-slide-view! app now clock)))
    (report-focus! app now)))

(defn- report-frame-error!
  "Tells the host once for each message."
  [app error]
  (let [message (str "A frame of the cloud failed: " (or (.-message error) error))]
    (js/console.error error)
    (when-not (contains? (:reported-errors @(:frame app)) message)
      (swap! (:frame app) update :reported-errors (fnil conj #{}) message)
      ((get-in app [:transport :send!]) (protocol/message :view/log {:message message})))))

(defn- drawn-pages
  "The layers with the pages that show, the board's during a tour."
  [app]
  (map :page-layer (cond-> []
                     (tour-state/touring? @(:state app)) (conj (board/on-board app))
                     (not (board/covers-cloud? app)) (conj app))))

(defn- moving?
  "Something will look different next frame."
  [app]
  (let [{:keys [pointer drag carried selecting arrival waiting-flight]} @(:frame app)]
    (boolean (or (:moved? pointer) drag carried selecting arrival waiting-flight (board/moving? app)
                 (some pages/changed? (drawn-pages app))
                 (navigation/flying? (:controller app))
                 (cloud-on-slide/moving? app)
                 (not (placement/settled? app))
                 (placement/spacing-moving? app)))))

(defn- camera-moved!
  "Keeps frames coming while the camera glides to rest."
  [app]
  (let [^js camera (or (cloud-on-slide/shown-camera app) (:camera app))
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
  "Frames are costly, or the board hides the cloud, and nothing has changed
  for a moment."
  [app now]
  (let [{:keys [busy-until frame-cost] :or {busy-until 0 frame-cost 0}} @(:frame app)
        costly-milliseconds 6]
    (and (or (> frame-cost costly-milliseconds) (board/covers-cloud? app)) (> now busy-until) (not (moving? app)))))

(defn- frame-due?
  "A large cloud at rest draws only as often as takes a fifth of the time,
  a third while minimaps wait, or half while a model moves, and at least
  once a second. A tour's board at rest draws a few times a second."
  [app now resting]
  (let [{:keys [drawn-at frame-cost reduced-motion?] :or {drawn-at 0 frame-cost 0}} @(:frame app)
        ;; A frame this early still counts, so a limit of 30 on a 60 Hz
        ;; display draws every second one.
        early-milliseconds 4
        drawing-share 0.2
        ;; A sea in motion needs more of them.
        animated-share 0.5
        building-share 0.35
        longest-wait-milliseconds 1000
        ;; On a slide at rest only the caret moves, and the sky at the rim.
        board-wait-milliseconds 250
        environment-wait (if-let [frames-per-second (:frames-per-second (display-settings/shown-environment @(:state app)))]
                           (- (/ 1000 frames-per-second) early-milliseconds)
                           0)
        building? (some pages/building? (drawn-pages app))
        resting-wait (cond
                       (not resting) 0
                       (and (board/covers-cloud? app) (not building?)) board-wait-milliseconds
                       :else (min longest-wait-milliseconds
                                  (/ frame-cost (cond
                                                  (and (not reduced-motion?) (models/animated? (:models app))) animated-share
                                                  building? building-share
                                                  :else drawing-share))))]
    (>= (- now drawn-at) (max environment-wait resting-wait))))

(defn- frame!
  "Asks for the next frame even when this one fails."
  [app now]
  (let [resting (resting? app now)]
    (when (frame-due? app now resting)
      (swap! (:frame app) assoc :drawn-at now :resting? resting)
      (let [started (js/performance.now)
            ;; The latest frame's weight against those before it.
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
  "Once the font is ready. Lays the pages out again when the width changed."
  [app]
  (let [width (text/character-width (camera/editor-font @(:state app)))]
    (when (not= width (:character-width @(:frame app)))
      (swap! (:frame app) assoc :character-width width)
      (let [state @(:state app)]
        (sync-view! app state state)))))

(defn- settle-sky!
  "Without easing, for the host's first settings."
  [app]
  (let [state @(:state app)
        night (sky-state/night-amount (:light (display-settings/shown-environment state)) (:theme-kind state) (local-hour))
        theme-key (palette/theme-key (sky-state/ink-amount night))]
    (swap! (:frame app) assoc :night night :theme-key theme-key :sky-settled? true)
    (hud/apply-theme! (:hud app) theme-key)))

(defn- on-host-message!
  "A terminal's output goes straight to its terminal, so a busy program
  costs the cloud nothing."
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
  "Until the host says. VS Code marks a webview's body with the theme's kind."
  []
  (if (some-> js/document .-body .-classList (.contains "vscode-light")) 0.0 1.0))

(defn- create-renderer
  "Clears only when told, since the frame draws in passes. The canvas has
  alpha for the windows below."
  [^js container]
  (let [^js renderer (three/WebGLRenderer. #js {:antialias true :alpha true :powerPreference "high-performance"})]
    (set! (.-autoClear renderer) false)
    (set! (.-outputColorSpace renderer) three/SRGBColorSpace)
    (set! (.-tabIndex (.-domElement renderer)) 0)
    (.appendChild container (.-domElement renderer))
    renderer))

(defn- outlive-crashes!
  "Whatever crashes the graphics, in any page of the window, takes the
  cloud's drawing too. After two crashes the browser refuses to draw for
  about two minutes and never comes back to it, so this keeps asking."
  [{:keys [^js renderer ^js container] :as app}]
  (let [^js canvas (.-domElement renderer)
        ^js lose-context (.getExtension (.getContext renderer) "WEBGL_lose_context")
        milliseconds-between-asks 3000
        asking (atom nil)
        lost! (fn [lost?]
                (dom/toggle-class! container "is-drawing-lost" lost?)
                (dispatch! app [:drawing-lost lost?]))]
    (.addEventListener canvas "webglcontextlost"
                       (fn []
                         (js/clearInterval @asking)
                         (reset! asking (js/setInterval #(.restoreContext lose-context) milliseconds-between-asks))
                         (lost! true)))
    (.addEventListener canvas "webglcontextrestored"
                       (fn []
                         (js/clearInterval @asking)
                         (pages/draw-again! (:page-layer app))
                         (board/draw-again! app)
                         (models/draw-again! (:models app))
                         (lost! false)))))

(defn- initial-frame [night]
  {:night night
   :theme-key (palette/theme-key (sky-state/ink-amount night))
   :character-width 0.5
   :lifts {}
   :pointer {:x 0 :y 0 :ndc-x 0 :ndc-y 0 :inside? false :moved? false}
   :dive {:pressure 0}
   :reduced-motion? (reduced-motion?)})

(defn- start-frames!
  "Waits for the labels' font, so labels are measured in it."
  [app]
  (let [begin! #(js/requestAnimationFrame (fn [now] (frame! app now)))]
    (-> (.load (.-fonts js/document) (str "700 16px " text/label-font-family))
        (.then begin! begin!))))

(defn- start-with!
  "Returns the app map."
  [^js container transport renderer]
  (let [near-plane 0.5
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
             :page-layer (pages/create-layer scene renderer)
             :board (board/create-board renderer)
             :cloud-on-slide (cloud-on-slide/create-view (:root hud-instance))
             :labels label-layer
             :results (results/create-layer (:root label-layer))
             :presence (presence-view/create-layer (:root label-layer) dispatch-to-app!)
             :caret-layer (editing-view/create-layer)
             :inspect-layer (inspect-view/create-layer)
             :find-layer (find-view/create-layer)
             :problem-layer (problems/create-layer)
             :models (models/create-layer)
             :input (typing/create-input container dispatch-to-app!
                                         #(shown/edited-buffer @(:state @app-holder)))
             :controller (navigation/create-controller camera)
             :hud hud-instance
             :grid (grid/create-grid (:root hud-instance) dispatch-to-app!)
             :sessions (sessions/create-layer dispatch-to-app! (:send! transport))
             :windows window-layer
             :state (atom ui-state/initial-state)
             :frame (atom frame)}]
    (reset! app-holder app)
    (swap! (:state window-layer) assoc :app app)
    (hud/apply-theme! hud-instance (:theme-key frame))
    (resize! app)
    (.observe (js/ResizeObserver. #(resize! app)) container)
    (outlive-crashes! app)
    (gestures/attach! app)
    (board-gestures/attach! app)
    (cloud-on-slide/attach! app)
    (restore-view! app (:view-state transport))
    ((:subscribe! transport) #(on-host-message! app %))
    (hud/update-hud! hud-instance @(:state app))
    (start-frames! app)
    (dispatch! app [:ready])
    app))

(defn start!
  "Calls `on-start` with the app map. For about two minutes after the
  graphics crash twice the browser won't draw, and this waits."
  [^js container transport on-start]
  (if-let [renderer (try (create-renderer container) (catch :default _error nil))]
    (on-start (start-with! container transport renderer))
    (let [milliseconds-between-tries 3000]
      (dom/replace-children! container
                             [:p.cannot-draw "Nothing can be drawn in 3D right now. After a crash of the graphics this lasts about two minutes. The cloud then opens by itself."])
      (js/setTimeout (fn []
                       (dom/replace-children! container nil)
                       (start! container transport on-start))
                     milliseconds-between-tries))))
