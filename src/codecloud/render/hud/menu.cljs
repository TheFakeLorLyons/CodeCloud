(ns codecloud.render.hud.menu
  "The right-click menu for a page, a folder's cloud, a window, the sky,
  or a tab of the grid, and the menu of definitions a name could mean. A
  page or folder right-clicked in the Views pane offers first to go to it
  in the cloud."
  (:require [codecloud.model.selection :as selection]
            [codecloud.model.source :as source]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.grid :as grid]
            [codecloud.render.hud.words :as words]
            [codecloud.render.typing :as typing]))

(defn- working-tree? [{:keys [snapshot]}]
  (= :working-tree (:id snapshot)))

(defn- pin-items
  "Ways to pin `item` to the grid, or to take it out: in a cell of its own
  while the grid has room, and beside the tab of the cell last clicked,
  or the last cell."
  [state item]
  (if (windows-state/pinned? state item)
    [["Unpin from the grid" [:unpin item]]]
    (let [{:keys [cells focused]} (:grid state)
          beside (if (contains? cells focused) focused (dec (count cells)))]
      (cond-> [["Pin to the grid" [:pin item]]]
        (< 0 (count cells) windows-state/grid-limit)
        (conj [(str "Pin as a tab beside " (grid/item-title state (windows-state/active-item (get cells beside))))
               [:pin item beside]])))))

(def ^:private go-to-label "Go to it in the cloud")

(defn- page-items [{:keys [snapshot focused-id moved-pages] :as state} namespace-id from]
  (let [node (get-in snapshot [:namespaces namespace-id])
        directory (page/directory node)
        path (:path (page/primary-file node))
        preview-kind (windows-state/file-kind path)
        bring-closer [(if (= namespace-id focused-id) "Set it back" "Bring it closer") [:click-namespace namespace-id]]]
    {:heading (scene/label-parts node)
     :items (cond-> (into (if (= :views from)
                            [[go-to-label [:go-to-page namespace-id]] bring-closer]
                            [bring-closer ["Fly to it" [:double-click-namespace namespace-id]]])
                          (pin-items state {:kind :page :id namespace-id}))
              (contains? moved-pages namespace-id) (conj ["Reset its position" [:put-back namespace-id]])
              true (conj ["Open in the editor" [:dive {:path path :line 1}]])
              preview-kind (into [["Open its preview" [:open-window {:kind preview-kind :source path}]]
                                  ["Pin next to its preview" [:pin-beside-preview namespace-id {:kind preview-kind :source path}]]])
              (working-tree? state) (into (concat (map-indexed (fn [index {:keys [title]}]
                                                                 [title [:run-page-command index namespace-id]])
                                                               (get-in state [:settings :page-commands]))
                                                  [["Run a command…" [:open-menu (assoc (:menu state) :kind :page-commands)]]
                                                   ["New file beside it" [:new-file directory]]]))
              true (into [["Show only it and its neighbors" [:show-only (visibility/neighborhood-patterns snapshot namespace-id)]]
                          ["Hide it" [:hide-page namespace-id]]
                          ["Hide its folder" [:hide-folder directory]]]))}))

(def ^:private open-palette-label "Open the command palette…")

(defn- page-command-items
  "The commands to run for page `namespace-id`: those featured for its
  language, then the whole palette, which runs the one picked for it."
  [{:keys [snapshot] :as state} namespace-id]
  (let [node (get-in snapshot [:namespaces namespace-id])]
    {:heading (scene/label-parts node)
     :items (conj (mapv (fn [{:keys [title] :as featured}] [title [:run-featured-command featured namespace-id]])
                        (page-commands/featured-for state (page/language-of node)))
                  [open-palette-label [:pick-page-command namespace-id] (typing/shortcut "Ctrl+Alt+R")])}))

(def ^:private palette-item
  [open-palette-label [:run-featured-command {:title "The command palette" :command "workbench.action.showCommands"} nil]])

(defn- sky-command-items
  "The commands featured for the sky, such as starting a REPL, those with
  args for a folder run in the cloud's root, then VS Code's own command
  palette."
  [state]
  {:heading nil
   :items (conj (mapv (fn [{:keys [title args] :as featured}]
                        (if args
                          [(page-commands/folder-title title "") [:run-folder-command featured ""]]
                          [title [:run-featured-command featured nil]]))
                      (page-commands/featured-for state :sky))
                palette-item)})

(defn- folder-command-items
  "The commands featured for a folder, each run in folder `path`, then VS
  Code's own command palette."
  [{:keys [cloud-name] :as state} path]
  {:heading (scene/directory-label path cloud-name)
   :items (conj (mapv (fn [{:keys [title] :as featured}]
                        [(page-commands/folder-title title path) [:run-folder-command featured path]])
                      (page-commands/featured-for state :folder))
                palette-item)})

(defn- folder-items [{:keys [lifted-folder cloud-name] :as state} path from]
  {:heading (scene/directory-label path cloud-name)
   :items (cond-> (let [bring-closer [(if (= path lifted-folder) "Set it back" "Bring it closer") [:click-folder path]]]
                    (if (= :views from)
                      [[go-to-label [:go-to-folder path]] bring-closer]
                      [bring-closer ["Fly to it" [:frame-directory path]]]))
            (working-tree? state) (conj ["New file in this folder" [:new-file path]])
            true (into [["Run a command…" [:open-menu (assoc (:menu state) :kind :folder-commands)]]
                        ["Show only this folder" [:show-only [(selection/directory-pattern path)]]]
                        ["Hide this folder" [:hide-folder path]]]))})

(defn- page-of-file
  "The page whose file is `path`, or nil."
  [{:keys [snapshot]} path]
  (some (fn [[namespace-id node]] (when (= path (:path (page/primary-file node))) namespace-id))
        (:namespaces snapshot)))

(defn- window-items [state window-id]
  (let [{:keys [kind source] :as window} (windows-state/window-of state window-id)
        source-page (when-not (= :web kind) (page-of-file state source))]
    {:heading {:prefix "" :leaf (windows-state/window-title window)}
     :items (-> [["Fly to it" [:fly-to-window window-id]]]
                (into (pin-items state {:kind :window :id window-id}))
                (cond-> source-page (conj ["Pin next to its source" [:pin-side-by-side {:kind :page :id source-page}
                                                                     {:kind :window :id window-id}]]))
                (into [["Reload" [:reload-window window-id]]
                       [(if (= :web kind) "Open in the browser" "Open in VS Code") [:reveal-window window-id]]
                       ["Close" [:close-window window-id]]]))}))

(defn- grid-tab-items
  "The menu of the tab at `tab-index` of the cell at `cell-index`: moving
  it to a cell of its own or beside another cell's tabs, and sending it
  back where it came from, or closing a session for good."
  [state cell-index tab-index]
  (let [cells (get-in state [:grid :cells])
        {:keys [tabs]} (get cells cell-index)
        {:keys [kind id] :as item} (get tabs tab-index)
        session? (= :repl kind)]
    (when item
      {:heading {:prefix "" :leaf (grid/item-title state item)}
       :items (-> []
                  (cond-> (and (> (count tabs) 1) (< (count cells) windows-state/grid-limit))
                    (conj ["Move to a cell of its own" [:move-grid-tab cell-index tab-index :new]]))
                  (into (keep-indexed (fn [other-index other]
                                        (when (not= other-index cell-index)
                                          [(str "Move beside " (grid/item-title state (windows-state/active-item other)))
                                           [:move-grid-tab cell-index tab-index other-index]]))
                                      cells))
                  (conj [(if session? "Back to the REPL pane" "Back to the cloud") [:close-grid-tab cell-index tab-index]])
                  (cond-> session? (conj ["Close the session" [:repl-close-tab id]])))})))

(defn- sky-items [{:keys [view-filter moved-pages grid] :as state}]
  {:heading nil
   :items (cond-> [["Show the whole cloud" [:frame-all]]]
            (seq (:cells grid)) (conj [(if (:shown? grid) "Hide the grid" "Show the grid") [:toggle-grid]])
            (visibility/filtering? view-filter) (conj ["Show everything" [:clear-filter]])
            (seq moved-pages) (conj ["Reset page positions" [:reset-page-positions]])
            (working-tree? state) (conj ["New file" [:new-file ""]])
            true (conj ["Run a command…" [:open-menu (assoc (:menu state) :kind :sky-commands)]]
                       ["Show a web page or file" [:toggle-windows-menu]]
                       ["Arrange" [:toggle-arrange-panel]]
                       ["Views" [:toggle-views-panel]]))})

(defn- definition-items [{definition-name :name :keys [choices]}]
  {:heading {:prefix "" :leaf definition-name}
   :items (for [{choice-name :name :keys [path line] :as location} choices]
            [(str choice-name " in " (source/file-name path) ", line " line) [:jump-to-choice location]])})

(defn- reference-items [{used-name :name :keys [choices]}]
  {:heading {:prefix "Uses of " :leaf used-name}
   :items (for [{:keys [path line] :as location} choices]
            [(str (source/file-name path) ", line " line) [:jump-to-choice location]])})

(defn- menu-items
  "{:heading :items} of the menu for what was right-clicked or which
  definition a name means, each item a [label event] pair."
  [{:keys [kind id path cell tab from] :as menu} state]
  (case kind
    :page (page-items state id from)
    :page-commands (page-command-items state id)
    :sky-commands (sky-command-items state)
    :folder-commands (folder-command-items state path)
    :folder (folder-items state path from)
    :definitions (definition-items menu)
    :references (reference-items menu)
    :window (window-items state id)
    :grid-tab (or (grid-tab-items state cell tab) {:heading nil :items []})
    (sky-items state)))

(defn- place-menu!
  "Puts the menu at the pointer, kept inside the window."
  [^js root {:keys [x y]} item-count]
  (let [menu-width 290
        item-height 34
        heading-height 44
        margin 8
        menu-height (+ heading-height (* item-height item-count))]
    (set! (.. root -style -left) (str (max margin (min x (- (.-innerWidth js/window) menu-width margin))) "px"))
    (set! (.. root -style -top) (str (max margin (min y (- (.-innerHeight js/window) menu-height margin))) "px"))))

(def panel
  {:id :menu
   :mount (fn [dispatch]
            {:root (dom/element [:div.hud-menu {:role "menu"}])
             :dispatch dispatch
             :shown (atom nil)})
   :update (fn [{:keys [root dispatch shown]} {:keys [menu] :as state}]
             (when (not= menu @shown)
               (reset! shown menu)
               (if menu
                 (let [{:keys [heading items]} (menu-items menu state)]
                   (dom/replace-children!
                    root
                    (list (when heading [:p.menu-heading (words/name-heading heading)])
                          (for [[label event shortcut] items]
                            [:button.menu-item {:role "menuitem" :on-click #(dispatch event)}
                             label
                             (when shortcut [:kbd.menu-shortcut shortcut])])))
                   (place-menu! root menu (count items))
                   (dom/toggle-class! root "is-open" true)
                   (js/setTimeout #(some-> (dom/find-in root ".menu-item") .focus) 0))
                 (dom/toggle-class! root "is-open" false))))})
