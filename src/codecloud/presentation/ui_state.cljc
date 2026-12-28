(ns codecloud.presentation.ui-state
  "The cloud view's state. `handle` takes an event and returns {:state :effects}."
  (:require [codecloud.model.ignored :as ignored]
            [codecloud.model.snapshot-difference :as snapshot-difference]
            [codecloud.presentation.agents :as agents]
            [codecloud.presentation.arrangement :as arrangement]
            [codecloud.presentation.arranging :as arranging]
            [codecloud.presentation.asking :as asking]
            [codecloud.presentation.assistant-state :as assistant-state]
            [codecloud.presentation.commit-history :as commit-history]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.editor-features :as editor-features]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.find-state :as find-state]
            [codecloud.presentation.handling :refer [changed quietly send-effect unchanged with-notice]]
            [codecloud.presentation.ignored-state :as ignored-state]
            [codecloud.presentation.jump-trail :as jump-trail]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.navigation :as navigation]
            [codecloud.presentation.new-files :as new-files]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.presentation.pairing :as pairing]
            [codecloud.presentation.panes :as panes]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.preview-state :as preview-state]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.search :as search]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.switches :as switches]
            [codecloud.presentation.tour-agent :as tour-agent]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.presentation.view-filters :as view-filters]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]))

(def initial-state
  (merge
   switches/starting
   {:snapshot nil
    :visible-ids #{}
    :visible-snapshot nil
    :working-snapshot nil
    :held-snapshots {}
    :requested-snapshot-id :working-tree
    :commits []
    :history-status :loading
    :playing? false
    :focused-id nil
    :lifted-folder nil
    :hovered-id nil
    :sky-mode environments/default-id
    :simple-color nil
    :spaces []
    :theme-kind :dark
    :display-mode :code
    :arrangement :folders
    :header-mode :beside
    :color-layers nil
    :custom-layers []
    :layer-registry layers/built-in
    :coloring nil
    :layer-contexts {}
    :active-layers #{}
    :default-layers #{}
    :page-colors {}
    :folder-hues {}
    :committed-view nil
    :side-by-side #{}
    :color-overrides {}
    :color-chooser nil
    :spread 1.0
    :moved-pages {}
    :open-panes #{}
    :dock panes/dock-defaults
    :left-dock panes/dock-defaults
    :named-views {}
    :view-filter visibility/no-filter
    :open-folders #{""}
    :menu nil
    :preview preview-state/initial
    :jump-trail jump-trail/initial
    :find find-state/initial
    :search search/closed
    :legend-open? false
    :status nil
    :drawing-lost? false
    :notices []
    :sources {}
    :source-order []
    :requested-sources #{}
    :arrival nil
    :awaited-place nil
    :editing nil
    :chord nil
    :buffers {}
    :document-epochs {}
    :dirty-paths #{}
    :settings {}
    :editor-font nil
    :editor-colors nil
    :editor-colors-read? false
    :cloud-name nil
    :repl repl-state/initial
    :inline-results {}
    :agents {:serving? false :url nil :agents [] :problem nil}
    :presence presence-state/initial
    :assistant assistant-state/initial
    :windows []
    :window-contents {}
    ;; The cloud file's models, by file, and the part a click chose.
    :listed-models {}
    :chosen-part nil
    :windows-menu-open? false
    :grid {:cells [] :shown? false :splits windows-state/even-splits}
    :tours tour-state/none-found
    :tour nil
    :board-split (tour-state/board-split nil)
    :ignored-open? false
    :ignored-listing {}
    :open-ignored-folders #{}
    :shown-ignored []}))

;; Messages from the host

(defn- take-init
  "`sessions` are those the host still has. The grid's others start afresh."
  [state {:keys [settings theme-kind sky-mode simple-color spaces cloud-name editor-font display-mode view-filter
                 arrangement header-mode color-layers color-overrides repl-geometry left-repl-geometry dock left-dock board-split
                 windows grid shown-ignored tour-places sessions intents] cloud-spread :spread :as message}]
  (let [chosen-layers (when (sequential? color-layers) (filterv keyword? color-layers))
        described-spaces (if (sequential? spaces) (vec spaces) [])
        chosen-colors (if (map? color-overrides) color-overrides {})
        shown-filter (if view-filter (merge visibility/no-filter view-filter) (:view-filter state))
        shown-headers (if header-mode (pairing/header-mode header-mode) (:header-mode state))
        updated (cond-> (assoc (merge state (switches/chosen message))
                               :settings (or settings {})
                               :host-intents (set (filter keyword? intents))
                               :theme-kind (or theme-kind :dark)
                               :spaces described-spaces
                               :sky-mode (:id (environments/environment-of sky-mode described-spaces))
                               :simple-color (environments/chosen-color simple-color)
                               :cloud-name cloud-name
                               :editor-font editor-font
                               :dock (panes/dock-layout dock)
                               :left-dock (panes/dock-layout left-dock)
                               :board-split (tour-state/board-split board-split)
                               :color-layers chosen-layers
                               :color-overrides chosen-colors
                               :coloring nil
                               :view-filter shown-filter
                               :header-mode shown-headers
                               :shown-ignored (ignored/chosen-paths shown-ignored))
                  display-mode (assoc :display-mode display-mode)
                  (map? tour-places) (assoc-in [:tours :places] tour-places)
                  arrangement (assoc :arrangement (:key (arrangement/arrangement arrangement)))
                  cloud-spread (assoc :spread (arranging/bounded-spread cloud-spread))
                  (repl-state/valid-geometry repl-geometry) (assoc-in [:repl :geometry] (repl-state/valid-geometry repl-geometry))
                  (repl-state/valid-geometry left-repl-geometry) (assoc-in [:repl :left-geometry]
                                                                           (repl-state/valid-geometry left-repl-geometry)))
        {restored :state restore-effects :effects}
        (windows-state/restored (cond
                                  (or (not= shown-filter (:view-filter state)) (not= shown-headers (:header-mode state)))
                                  (shown/with-visibility updated)
                                  (or (not= chosen-colors (:color-overrides state)) (not= chosen-layers (:color-layers state)))
                                  (layer-coloring/recolored updated)
                                  :else updated)
                                {:windows windows :grid grid})
        {revived :state revive-effects :effects} (repl-state/revived restored sessions)]
    {:state revived :effects (into restore-effects revive-effects)}))

(defn- take-views [state {:keys [views color-layers models commands]}]
  (let [custom-layers (vec color-layers)
        named-views (or views {})
        layers-changed? (not= custom-layers (:custom-layers state))
        views-changed? (not= named-views (:named-views state))
        updated (cond-> (assoc state :named-views named-views :cloud-commands commands)
                  layers-changed? (assoc :custom-layers custom-layers :layer-registry (layers/registry custom-layers)))]
    (windows-state/with-listed-models (cond
                                        views-changed? (shown/with-visibility updated)
                                        layers-changed? (layer-coloring/recolored updated)
                                        :else updated)
                                      models)))

(defn- take-snapshot [state {received :snapshot}]
  (let [snapshot (editor-features/with-editor-definitions received (:editor-answers state))
        state (cond-> (update state :held-snapshots snapshot-difference/holding received)
                (= :working-tree (:id snapshot)) (-> (assoc :working-snapshot snapshot) shown/settle-buffers))]
    (if (= (:id snapshot) (:requested-snapshot-id state))
      (navigation/reach-awaited (shown/show-snapshot state snapshot))
      (unchanged state))))

(defn- take-sources
  "Keeps the most recent. Inline results stay on lines that still read the same."
  [state {:keys [snapshot-id entries]}]
  (let [kept-sources 160
        arrived-keys (mapv :source-key entries)
        order (into (vec (remove (set arrived-keys) (:source-order state))) arrived-keys)
        evicted (drop-last kept-sources order)
        result-paths (into #{} (map (comp first key)) (:inline-results state))
        checked (if (and (= :working-tree snapshot-id) (seq result-paths))
                  (reduce (fn [checked {:keys [path text]}]
                            (if (contains? result-paths path)
                              (edit-session/results-still-matching checked path (editing-state/text-lines (or text "")))
                              checked))
                          state
                          (mapcat :files entries))
                  state)
        [asked ask-effects] (if (= :working-tree snapshot-id)
                              (editor-features/asked-about-sources checked entries)
                              [checked []])]
    (apply changed
           (-> asked
               (update :requested-sources #(reduce disj % arrived-keys))
               (assoc :source-order (vec (take-last kept-sources order)))
               (assoc :sources (apply dissoc
                                      (into (:sources state) (map (juxt :source-key :files)) entries)
                                      evicted)))
           (concat (map (fn [arrived-key] [:source-arrived arrived-key]) arrived-keys) ask-effects))))

(defn- arrive [state message]
  (let [[state lift-effects] (shown/set-down-everything (shown/stop-editing state))
        state (assoc state
                     :arrival (select-keys message [:path :line :text-scale])
                     :menu nil
                     :playing? false)
        {:keys [state effects]} (if (= :working-tree (get-in state [:snapshot :id]))
                                  (shown/arrival-effects (assoc state :requested-snapshot-id :working-tree))
                                  (shown/select-snapshot state :working-tree))]
    {:state state :effects (into lift-effects effects)}))

(defn- take-snapshot-difference
  "Asks for a snapshot still wanted whole when its base isn't held."
  [state {:keys [base parts] :as difference}]
  (let [snapshot-id (:id parts (:id base))]
    (if-let [snapshot (snapshot-difference/rebuilt (:held-snapshots state) difference)]
      (take-snapshot state {:snapshot snapshot})
      (if (or (= :working-tree snapshot-id) (= snapshot-id (:requested-snapshot-id state)))
        (changed state (send-effect :view/select-snapshot {:snapshot-id snapshot-id :whole? true}))
        (unchanged state)))))

;; Routing

(declare handle)

(defn- take-answer [state message]
  (let [[state event] (asking/answered state message)]
    (if event (handle state event) (unchanged state))))

(def feature-message-handlers
  "No two features take the same message."
  [commit-history/message-handlers
   edit-session/message-handlers
   agents/message-handlers
   new-files/message-handlers
   windows-state/message-handlers
   page-commands/message-handlers
   tour-state/message-handlers
   ignored-state/message-handlers
   repl-state/message-handlers
   assistant-state/message-handlers])

(def ^:private message-handlers
  (apply merge
         {:host/init take-init
          :host/answer take-answer
          :host/views take-views
          :host/snapshot (new-files/carrying-pending-edit take-snapshot true)
          :host/snapshot-patch (new-files/carrying-pending-edit take-snapshot-difference true)
          :host/sources (new-files/carrying-pending-edit take-sources false)
          :host/status (quietly (fn [state {:keys [message progress]}]
                                  (assoc state :status (when message {:message message :progress progress}))))
          :host/theme (quietly (fn [state {:keys [theme-kind]}] (assoc state :theme-kind theme-kind)))
          :host/editor-colors (quietly (fn [state {:keys [code-colors]}]
                                         (assoc state :editor-colors code-colors :editor-colors-read? true)))
          :host/notice (quietly (fn [state {:keys [message]}] (with-notice state message)))
          :host/shown (fn [state _message] (changed state [:return-from-dive]))
          :host/arrive arrive
          :host/diagnostics (quietly (fn [state {:keys [files]}] (assoc state :diagnostics (or files {}))))
          :host/tabs (quietly (fn [state {:keys [tabs]}] (assoc state :editor-tabs (vec tabs))))}
         feature-message-handlers))

(def feature-handlers
  "No two features take the same event."
  [navigation/handlers
   display-settings/handlers
   switches/handlers
   panes/handlers
   arranging/handlers
   view-filters/handlers
   search/handlers
   commit-history/handlers
   committed-view/handlers
   edit-session/handlers
   new-files/handlers
   agents/handlers
   repl-state/handlers
   assistant-state/handlers
   windows-state/handlers
   page-commands/handlers
   tour-state/handlers
   tour-agent/handlers
   ignored-state/handlers])

(def ^:private event-handlers
  (apply merge
         {:host (fn [state message]
                  (if-let [handler (get message-handlers (:type message))]
                    (handler state message)
                    (unchanged state)))
          :ready (fn [state] (changed state (send-effect :view/ready {})))
          :drawing-lost (quietly (fn [state lost?] (assoc state :drawing-lost? lost?)))
          :open-menu (quietly (fn [state menu] (assoc state :menu menu :preview preview-state/initial)))
          :dismiss-notice (quietly (fn [state notice-index]
                                     (update state :notices
                                             (fn [notices]
                                               (vec (keep-indexed (fn [index notice] (when (not= index notice-index) notice))
                                                                  notices))))))}
         feature-handlers))

(defn handle
  "`event` is [type & arguments]. An unknown one changes nothing."
  [state [event-type & arguments]]
  (if-let [handler (get event-handlers event-type)]
    (navigation/with-tour-steps state (update (apply handler state arguments) :state #(kept-parts/follow state %)))
    (unchanged state)))
