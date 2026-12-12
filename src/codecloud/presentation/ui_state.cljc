(ns codecloud.presentation.ui-state
  "The cloud view's state and its changes. `handle` routes an event to its
  handler, which maps the state and the event's arguments to {:state
  :effects}, effects being data for the renderer. Each feature's handlers
  live in its own namespace, and the host's messages arrive here."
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
            [codecloud.presentation.view-filters :as view-filters]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]))

(def initial-state
  {:snapshot nil
   :visible-ids #{}
   :visible-snapshot nil
   :working-snapshot nil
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
   :layer-contexts {}
   :active-layers #{}
   :default-layers #{}
   :page-colors {}
   :folder-hues {}
   :tint-clouds? true
   :committed-view nil
   :committed-hides-new? true
   :color-overrides {}
   :color-chooser nil
   :spread 1.0
   :moved-pages {}
   :arrange-open? false
   :totals-open? false
   :title-summary-hidden? false
   :auto-hide-bars? false
   :inspector-minimized? false
   :dock panes/dock-defaults
   :named-views {}
   :view-filter visibility/no-filter
   :views-open? false
   :open-folders #{""}
   :menu nil
   :preview preview-state/initial
   :jump-trail jump-trail/initial
   :find find-state/initial
   :inspector-hidden? false
   :search search/closed
   :legend-open? false
   :status nil
   :notices []
   :sources {}
   :source-order []
   :requested-sources #{}
   :arrival nil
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
   :windows-menu-open? false
   :grid {:cells [] :shown? false :splits windows-state/even-splits}
   :ignored-open? false
   :ignored-listing {}
   :open-ignored-folders #{}
   :shown-ignored []})

;; Messages from the host

(defn- take-init
  "The state with the settings and preferences the host sends first, and
  a new session in place of each the grid held that ended with VS Code,
  `sessions` naming those the host still has."
  [state {:keys [settings theme-kind sky-mode simple-color spaces cloud-name editor-font display-mode view-filter
                 arrangement header-mode color-layers color-overrides totals-open? tint-clouds? committed-hides-new?
                 inspector-minimized? inspector-hidden? repl-geometry dock title-summary-hidden? auto-hide-bars? windows grid
                 shown-ignored sessions intents] cloud-spread :spread}]
  (let [chosen-layers (when (sequential? color-layers) (vec (filter keyword? color-layers)))
        described-spaces (if (sequential? spaces) (vec spaces) [])
        chosen-colors (if (map? color-overrides) color-overrides {})
        shown-filter (if view-filter (merge visibility/no-filter view-filter) (:view-filter state))
        shown-headers (if header-mode (pairing/header-mode header-mode) (:header-mode state))
        updated (cond-> (assoc state
                               :settings (or settings {})
                               :host-intents (set (filter keyword? intents))
                               :theme-kind (or theme-kind :dark)
                               :spaces described-spaces
                               :sky-mode (:id (environments/environment-of sky-mode described-spaces))
                               :simple-color (environments/chosen-color simple-color)
                               :cloud-name cloud-name
                               :editor-font editor-font
                               :totals-open? (true? totals-open?)
                               :title-summary-hidden? (true? title-summary-hidden?)
                               :auto-hide-bars? (true? auto-hide-bars?)
                               :inspector-minimized? (true? inspector-minimized?)
                               :inspector-hidden? (true? inspector-hidden?)
                               :dock (panes/dock-layout dock)
                               :tint-clouds? (not (false? tint-clouds?))
                               :committed-hides-new? (not (false? committed-hides-new?))
                               :color-layers chosen-layers
                               :color-overrides chosen-colors
                               :view-filter shown-filter
                               :header-mode shown-headers
                               :shown-ignored (ignored/chosen-paths shown-ignored))
                  display-mode (assoc :display-mode display-mode)
                  arrangement (assoc :arrangement (:key (arrangement/arrangement arrangement)))
                  cloud-spread (assoc :spread (arranging/bounded-spread cloud-spread))
                  (repl-state/valid-geometry repl-geometry) (assoc-in [:repl :geometry] (repl-state/valid-geometry repl-geometry)))
        {restored :state restore-effects :effects}
        (windows-state/restored (cond
                                  (or (not= shown-filter (:view-filter state)) (not= shown-headers (:header-mode state)))
                                  (shown/with-visibility updated)
                                  (not= chosen-colors (:color-overrides state)) (layer-coloring/recolored updated true)
                                  (not= chosen-layers (:color-layers state)) (layer-coloring/recolored updated false)
                                  :else updated)
                                {:windows windows :grid grid})
        {revived :state revive-effects :effects} (repl-state/revived restored sessions)]
    {:state revived :effects (into restore-effects revive-effects)}))

(defn- take-views
  "The state with the cloud file's named views and color layers."
  [state {:keys [views color-layers]}]
  (let [custom-layers (vec color-layers)
        named-views (or views {})
        layers-changed? (not= custom-layers (:custom-layers state))
        views-changed? (not= named-views (:named-views state))
        updated (cond-> (assoc state :named-views named-views)
                  layers-changed? (assoc :custom-layers custom-layers :layer-registry (layers/registry custom-layers)))]
    (unchanged (cond
                 views-changed? (shown/with-visibility updated)
                 layers-changed? (layer-coloring/recolored updated true)
                 :else updated))))

(defn- take-snapshot [state message]
  (let [snapshot (editor-features/with-editor-definitions (:snapshot message) (:editor-answers state))
        state (cond-> state
                (= :working-tree (:id snapshot)) (-> (assoc :working-snapshot snapshot) shown/settle-buffers))]
    (if (= (:id snapshot) (:requested-snapshot-id state))
      (shown/show-snapshot state snapshot)
      (unchanged state))))

(defn- take-sources
  "The state holding arrived source texts, keeping the most recent, and
  keeping inline results only on working-tree lines that still read as
  they did."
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

(defn- arrive
  "Starts the view at the line the viewer zoomed out of in the editor."
  [state message]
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
  "The state taking the working tree's snapshot that `difference` makes
  of the one it holds, as a whole snapshot arriving would, or, when it
  holds another, asking the host for the snapshot whole."
  [state difference]
  (let [held (:working-snapshot state)]
    (if (snapshot-difference/applies-to? difference held)
      ((new-files/carrying-pending-edit take-snapshot true) state {:snapshot (snapshot-difference/patched held difference)})
      (changed state (send-effect :view/select-snapshot {:snapshot-id :working-tree})))))

;; Routing

(declare handle)

(defn- take-answer
  "Finishes the event waiting on the host's answer."
  [state message]
  (let [[state event] (asking/answered state message)]
    (if event (handle state event) (unchanged state))))

(def feature-message-handlers
  "Each feature's handlers of the host's messages, by the message's
  :type. No two features handle the same message."
  [commit-history/message-handlers
   edit-session/message-handlers
   agents/message-handlers
   new-files/message-handlers
   windows-state/message-handlers
   page-commands/message-handlers
   ignored-state/message-handlers
   repl-state/message-handlers
   assistant-state/message-handlers])

(def ^:private message-handlers
  "Each host message's handler, by its :type. A handler takes the state
  and the message."
  (apply merge
         {:host/init take-init
          :host/answer take-answer
          :host/views take-views
          :host/snapshot (new-files/carrying-pending-edit take-snapshot true)
          :host/snapshot-patch take-snapshot-difference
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
  "Each feature's event handlers, by the event's first element. No two
  features handle the same event."
  [navigation/handlers
   display-settings/handlers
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
   ignored-state/handlers])

(def ^:private event-handlers
  "Each event's handler, by the event's first element. A host message
  arrives as [:host message] and routes again on its :type."
  (apply merge
         {:host (fn [state message]
                  (if-let [handler (get message-handlers (:type message))]
                    (handler state message)
                    (unchanged state)))
          :ready (fn [state] (changed state (send-effect :view/ready {})))
          :open-menu (quietly (fn [state menu] (assoc state :menu menu :preview preview-state/initial)))
          :dismiss-notice (quietly (fn [state notice-index]
                                     (update state :notices
                                             (fn [notices]
                                               (vec (keep-indexed (fn [index notice] (when (not= index notice-index) notice))
                                                                  notices))))))}
         feature-handlers))

(defn handle
  "Applies one event, a vector led by its type, to the state. An event
  without a handler changes nothing."
  [state [event-type & arguments]]
  (if-let [handler (get event-handlers event-type)]
    (apply handler state arguments)
    (unchanged state)))

(defn handle-all
  "Applies events in order, collecting every effect."
  [state events]
  (reduce (fn [{:keys [state effects]} event]
            (let [outcome (handle state event)]
              {:state (:state outcome) :effects (into effects (:effects outcome))}))
          {:state state :effects []}
          events))
