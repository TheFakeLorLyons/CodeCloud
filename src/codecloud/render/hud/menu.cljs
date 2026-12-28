(ns codecloud.render.hud.menu
  "The right-click menu, and the menu of definitions a name could mean."
  (:require [codecloud.model.selection :as selection]
            [codecloud.model.source :as source]
            [codecloud.model.uncommitted :as uncommitted]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.models :as models]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.tour-agent :as tour-agent]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.grid :as grid]
            [codecloud.render.hud.words :as words]
            [codecloud.render.typing :as typing]))

(defn- working-tree? [{:keys [snapshot]}]
  (= :working-tree (:id snapshot)))

(defn- pin-items [state item]
  (if (windows-state/pinned? state item)
    [["Unpin from the grid" [:unpin item]]]
    (let [{:keys [cells focused]} (:grid state)
          beside (if (contains? cells focused) focused (dec (count cells)))]
      (cond-> [["Pin to the grid" [:pin item]]]
        (< 0 (count cells) windows-state/grid-limit)
        (conj [(str "Pin as a tab beside " (grid/item-title state (windows-state/active-item (get cells beside))))
               [:pin item beside]])))))

(def ^:private go-to-label "Go to it in the cloud")

(defn- review-items
  "When something in the files or the folder at `paths` has changed."
  [{:keys [working-snapshot]} paths]
  (when (seq (uncommitted/changed-files working-snapshot paths))
    [["Review its changes" [:review-changes paths]]]))

(defn- page-commands-for [namespace-id commands]
  (for [{:keys [title] :as command} commands]
    [title [:run-page-command command namespace-id]]))

(defn- page-items
  "`line-pointed` is {:path :line} of the code on a slide."
  [{:keys [snapshot focused-id moved-pages] :as state} namespace-id from {line-path :path :keys [line] :as line-pointed}]
  (let [node (get-in snapshot [:namespaces namespace-id])
        directory (page/directory node)
        path (page/primary-path node)
        preview-kind (windows-state/file-kind path)
        bring-closer [(if (= namespace-id focused-id) "Set it back" "Bring it closer") [:click-namespace namespace-id]]]
    {:heading (scene/label-parts node)
     :items (cond-> (into (case from
                            :views [[go-to-label [:go-to-page namespace-id]] bring-closer]
                            :slide (cond-> [[go-to-label [:go-to-code (assoc line-pointed :namespace-id namespace-id)]]]
                                     (not= namespace-id focused-id) (conj bring-closer))
                            [bring-closer ["Fly to it" [:double-click-namespace namespace-id]]])
                          (pin-items state {:kind :page :id namespace-id}))
              (contains? moved-pages namespace-id) (conj ["Reset its position" [:put-back namespace-id]])
              true (conj [(if (working-tree? state) "Open in the editor" "Open this version in the editor")
                          (if (= :slide from) [:open-beside line-path line] [:dive {:path path :line 1}])])
              preview-kind (into [["Open its preview" [:open-window {:kind preview-kind :source path}]]
                                  ["Pin next to its preview" [:pin-beside-preview namespace-id {:kind preview-kind :source path}]]])
              (working-tree? state) (into (concat (page-commands-for namespace-id (page-commands/listed state))
                                                  (review-items state (mapv :path (:files node)))
                                                  [["Ask for a tour of this" [:wish-for-tour (tour-agent/wish-for-page state namespace-id)]]
                                                   ["Add to a tour" [:add-to-tour namespace-id]]
                                                   ["Run a command…" [:open-menu (assoc (:menu state) :kind :page-commands)]]
                                                   ["New file beside it" [:new-file directory]]]))
              true (into [["Show only it and its neighbors" [:show-only (visibility/neighborhood-patterns snapshot namespace-id)]]
                          ["Hide it" [:hide-page namespace-id]]
                          ["Hide its folder" [:hide-folder directory]]]))}))

(def ^:private open-palette-label "Open the command palette…")

(defn- page-command-items
  "Those featured for its language, then the whole palette."
  [{:keys [snapshot] :as state} namespace-id]
  (let [node (get-in snapshot [:namespaces namespace-id])]
    {:heading (scene/label-parts node)
     :items (conj (vec (page-commands-for namespace-id (page-commands/featured-for state (page/language-of node))))
                  [open-palette-label [:pick-page-command namespace-id] (typing/shortcut "Ctrl+Alt+R")])}))

(defn- command-items
  "For `place`, :sky or :folder. Those with args run in `folder`."
  [state place folder]
  (conj (mapv (fn [{:keys [title args] :as featured}]
                (if args
                  [(page-commands/folder-title title folder) [:run-command featured folder]]
                  [title [:run-command featured nil]]))
              (page-commands/featured-for state place))
        [open-palette-label [:run-command {:title "The command palette" :command "workbench.action.showCommands"} nil]]))

(defn- folder-items [{:keys [lifted-folder cloud-name] :as state} path from]
  {:heading (scene/directory-label path cloud-name)
   :items (cond-> (let [bring-closer [(if (= path lifted-folder) "Set it back" "Bring it closer") [:click-folder path]]]
                    (if (= :views from)
                      [[go-to-label [:go-to-folder path]] bring-closer]
                      [bring-closer ["Fly to it" [:frame-directory path]]]))
            (working-tree? state) (into (concat (review-items state [path])
                                                [["Ask for a tour of this" [:wish-for-tour (tour-agent/wish-for-folder path)]]
                                                 ["New file in this folder" [:new-file path]]]))
            true (into [["Run a command…" [:open-menu (assoc (:menu state) :kind :folder-commands)]]
                        ["Show only this folder" [:show-only [(selection/directory-pattern path)]]]
                        ["Hide this folder" [:hide-folder path]]]))})

(def ^:private most-makers
  "Lines a part's menu lists, nearest to its making first."
  4)

(defn- model-items
  "Of a whole model, or of the part of it under the pointer."
  [state window-id {:keys [part made-by]}]
  (let [title (windows-state/window-title (windows-state/window-of state window-id))]
    {:heading {:prefix "" :leaf (or (:name part) title)}
     :items (-> []
                (into (comp (keep models/place)
                            (take most-makers)
                            (map (fn [{:keys [path line] :as place}]
                                   [(str "Go to " (source/file-name path) ", line " line) [:go-to-made-by place]])))
                      made-by)
                (into [["Fly to the model" [:fly-to-window window-id]]
                       ["Build it again" [:reload-window window-id]]
                       [(str "Open " title " in VS Code") [:reveal-window window-id]]
                       ["Hide it" [:toggle-window-shown window-id]]]))}))

(defn- window-items [state window-id]
  (let [{:keys [kind source] :as window} (windows-state/window-of state window-id)
        source-page (when-not (= :web kind) (file-texts/namespace-for-path (:snapshot state) source))]
    {:heading {:prefix "" :leaf (windows-state/window-title window)}
     :items (-> [["Fly to it" [:fly-to-window window-id]]]
                (into (pin-items state {:kind :window :id window-id}))
                (cond-> source-page (conj ["Pin next to its source" [:pin-side-by-side {:kind :page :id source-page}
                                                                     {:kind :window :id window-id}]]))
                (into [["Reload" [:reload-window window-id]]
                       [(if (= :web kind) "Open in the browser" "Open in VS Code") [:reveal-window window-id]]
                       ["Close" [:close-window window-id]]]))}))

(defn- grid-tab-items [state cell-index tab-index]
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
                       ["Arrange" [:toggle-pane :arrange]]
                       ["Views" [:toggle-pane :views]]))})

(defn- definition-items [{definition-name :name :keys [choices]}]
  {:heading {:prefix "" :leaf definition-name}
   :items (for [{choice-name :name :keys [path line] :as location} choices]
            [(str choice-name " in " (source/file-name path) ", line " line) [:jump-to-choice location]])})

(defn- reference-items [{used-name :name :keys [choices]}]
  {:heading {:prefix "Uses of " :leaf used-name}
   :items (for [{:keys [path line] :as location} choices]
            [(str (source/file-name path) ", line " line) [:jump-to-choice location]])})

(defn- outside-items
  "Of a slide's file that the cloud leaves out."
  [{:keys [path line]}]
  {:heading {:prefix "" :leaf (source/file-name path)}
   :items [["Open in the editor" [:open-beside path line]]]})

(defn- menu-items
  "{:heading :items}, each item [label event]."
  [{:keys [kind id path cell tab from part line-pointed] :as menu} state]
  (case kind
    :page (if id
            ;; A slide shows the code now, whatever the cloud shows.
            (page-items (cond-> state (= :slide from) (assoc :snapshot (:working-snapshot state))) id from line-pointed)
            (outside-items line-pointed))
    :page-commands (page-command-items state id)
    :sky-commands {:heading nil :items (command-items state :sky "")}
    :folder-commands {:heading (scene/directory-label path (:cloud-name state)) :items (command-items state :folder path)}
    :folder (folder-items state path from)
    :definitions (definition-items menu)
    :references (reference-items menu)
    :window (window-items state id)
    :part (model-items state id part)
    :grid-tab (or (grid-tab-items state cell tab) {:heading nil :items []})
    (sky-items state)))

(defn- events-of
  "From a slide, what needs the cloud leaves the tour for the page first."
  [{:keys [from id]} [event-type :as event]]
  (let [stays #{:go-to-code :open-beside :open-menu :add-to-tour :review-changes}]
    (cond->> [event]
      (and (= :slide from) (not (stays event-type))) (cons [:leave-tour-for-page id]))))

(defn- place-menu! [^js root {:keys [x y]} item-count]
  (let [menu-width 290
        item-height 34
        heading-height 44
        margin 8
        menu-height (+ heading-height (* item-height item-count))]
    (set! (.. root -style -left) (str (max margin (min x (- (.-innerWidth js/window) menu-width margin))) "px"))
    (set! (.. root -style -top) (str (max margin (min y (- (.-innerHeight js/window) menu-height margin))) "px"))))

(def panel
  {:id :menu
   :mount (fn [_dispatch]
            {:root (dom/element [:div.hud-menu {:role "menu"}])})
   :update (fn [{:keys [root dispatch shown]} {:keys [menu] :as state}]
             (dom/on-change! shown :menu menu
                             (fn []
                               (dom/toggle-class! root "is-open" (some? menu))
                               (when menu
                                 (let [{:keys [heading items]} (menu-items menu state)]
                                   (dom/replace-children!
                                    root
                                    (list (when heading [:p.menu-heading (words/name-heading heading)])
                                          (for [[label event shortcut] items]
                                            [:button.menu-item {:role "menuitem" :on-click #(run! dispatch (events-of menu event))}
                                             label
                                             (when shortcut [:kbd.menu-shortcut shortcut])])))
                                   (place-menu! root menu (count items))
                                   (js/setTimeout #(some-> (dom/find-in root ".menu-item") .focus) 0))))))})
