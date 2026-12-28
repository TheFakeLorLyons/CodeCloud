(ns codecloud.render.hud.views
  "The Views pane: display switches, named views, filters, windows, and
  what the cloud leaves out. The folder tree is built once per snapshot, to
  keep focus and scroll."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.model.ignored :as ignored]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.visibility :as visibility]
            [codecloud.presentation.windows-state :as windows-state]
            [codecloud.render.dom :as dom]
            [codecloud.render.hud.dock :as dock]
            [codecloud.render.icons :as icons]
            [codecloud.render.typing :as typing]))

(defn- section
  "Closes from its heading. `open-key` is where the state says it is open,
  a switch unless there is an `event` to flip it."
  [dispatch {:keys [class heading title open-key event]} & content]
  [:section.visibility-section {:class class}
   [:h3
    [:button.section-toggle {:type "button"
                             :title title
                             :data-section (name open-key)
                             :on-click #(dispatch (or event [:toggle open-key]))}
     icons/disclosure
     [:span heading]]]
   content])

(defn- show-sections! [^js root state]
  (doseq [^js heading (array-seq (.querySelectorAll root "[data-section]"))
          :let [open? (boolean (get state (keyword (.getAttribute heading "data-section"))))]]
    (.setAttribute heading "aria-expanded" (str open?))
    (dom/toggle-class! heading "is-open" open?)
    (dom/toggle-class! (.closest heading "section") "is-closed" (not open?))))

(defn- view-options [dispatch named-views]
  (section dispatch {:heading "Saved views" :open-key :saved-views-open?}
           [:div.view-options
            [:button.view-option {:data-view "" :on-click #(dispatch [:clear-filter])} "Everything"]
            (for [view-label (sort (keys named-views))]
              [:button.view-option {:data-view view-label :on-click #(dispatch [:toggle-view view-label])}
               view-label])]))

(defn- toggle-row [attribute value label on-toggle]
  [:label.visibility-row
   [:input.visibility-toggle {:type "checkbox" attribute value :on-change (fn [_event] (on-toggle))}]
   [:span.visibility-name label]
   [:span.visibility-count]])

(defn- kind-section [dispatch heading open-key kind-ids]
  (section dispatch {:heading heading :open-key open-key}
           [:ul.visibility-list
            (for [kind-id kind-ids]
              [:li (toggle-row :data-language (name kind-id) (:label (catalog/language kind-id))
                               #(dispatch [:toggle-language kind-id]))])]))

(defn- kind-sections [dispatch snapshot]
  (let [{file-types true languages false} (->> (vals (:namespaces snapshot))
                                               (map page/language-of)
                                               distinct
                                               (sort-by (comp :label catalog/language))
                                               (group-by catalog/file-type?))]
    (list (when (> (count languages) 1) (kind-section dispatch "Languages" :languages-open? languages))
          (when (seq file-types) (kind-section dispatch "File types" :file-types-open? file-types)))))

(defn- page-item [dispatch snapshot namespace-id]
  [:li.tree-page
   (toggle-row :data-page namespace-id (:leaf (scene/label-parts (get-in snapshot [:namespaces namespace-id])))
               #(dispatch [:toggle-page namespace-id]))])

(defn- folder-item [dispatch snapshot open-folders cloud-name {:keys [path page-ids folders]}]
  (let [open? (contains? open-folders path)
        {:keys [leaf]} (scene/directory-label path cloud-name)]
    [:li.tree-folder
     [:div.tree-row
      [:button.tree-disclosure {:class (when open? "is-open")
                                :data-disclosure path
                                :aria-expanded (str open?)
                                :aria-label (str (if open? "Close " "Open ") leaf)
                                :on-click #(dispatch [:toggle-folder-open path])}
       icons/disclosure]
      (toggle-row :data-folder path leaf #(dispatch [:toggle-folder path]))]
     (when open?
       [:ul.tree-children
        (map #(folder-item dispatch snapshot open-folders cloud-name %) folders)
        (map #(page-item dispatch snapshot %) page-ids)])]))

(defn- save-view-form [dispatch]
  [:form.save-view {:on-submit (fn [^js event]
                                 (.preventDefault event)
                                 (let [^js input (.querySelector (.-target event) "input")]
                                   (dispatch [:save-view (.-value input)])
                                   (set! (.-value input) "")))}
   [:label {:for "codecloud-view-name"} "Save as a view"]
   [:div.save-view-row
    [:input#codecloud-view-name {:type "text" :placeholder "View name" :autocomplete "off" :spellcheck "false"}]
    [:button.action-button.is-primary {:type "submit"} "Save view"]]])

(def ^:private display-switches
  "Under HUD appearance. `on?` takes the state."
  [{:class "names-only-toggle" :label "Show names only (N)" :event [:toggle-display-mode]
    :on? #(= :names (:display-mode %))}
   {:class "hide-lines-toggle" :label "Hide the dependency lines (L)" :event [:toggle :lines-hidden?] :on? :lines-hidden?
    :title "Draws the pages alone, which is lighter on a large cloud. The inspector still lists what each page uses."}
   {:class "flip-ui-toggle" :label "Flip the UI to the left" :event [:toggle :ui-flipped?] :on? :ui-flipped?
    :title "Puts the toolbar and panes on the left, and the cloud's name and the REPL on the right. Each side keeps its own sizes."}
   {:class "title-summary-toggle" :label "Hide totals and hidden folders" :event [:toggle :title-summary-hidden?]
    :on? :title-summary-hidden?}
   {:class "toolbar-colors-toggle" :label "Color the toolbar's icons" :event [:toggle-toolbar-colors]
    :on? #(not= :plain (get-in % [:settings :toolbar-colors]))}
   {:class "auto-hide-toggle" :label "Auto-hide the toolbars (T)" :event [:toggle :auto-hide-bars?] :on? :auto-hide-bars?
    :title "Hides the toolbar, the cloud's name, and the timeline until the pointer reaches their edge"}
   {:class "hide-inspector-toggle" :label "Hide the inspector (I)" :event [:toggle :inspector-hidden?] :on? :inspector-hidden?
    :title "Keeps the details of the page or folder brought closer from showing at all"}])

(defn- switch-row [dispatch {:keys [class label title event]}]
  [:label.visibility-row {:title title}
   [:input {:class class :type "checkbox" :on-change (fn [_event] (dispatch event))}]
   [:span.visibility-name label]])

(defn- display-section [dispatch]
  (section dispatch {:heading "HUD appearance" :open-key :appearance-open?}
           [:div.views-switches (map #(switch-row dispatch %) display-switches)]))

(defn- preview-switch []
  (let [key-name (if (typing/mac?) "Cmd" "Ctrl")]
    {:class "definition-preview-toggle"
     :label (str "Preview definitions while " key-name " is held")
     :title (str "Holding " key-name " over a name previews its definition at the pointer, "
                 "and the wheel scrolls through its file, except over a cell of the grid, "
                 "where it zooms the cell. " key-name "-click goes to the definition either way.")
     :event [:toggle-definition-preview]
     :on? display-settings/definition-preview?}))

(defn- peeking-section [dispatch]
  (section dispatch {:heading "Code peeking" :open-key :peeking-open?}
           (switch-row dispatch (preview-switch))))

(defn- show-switches! [^js root state]
  (doseq [{:keys [class on?]} (conj display-switches (preview-switch))]
    (set! (.-checked ^js (dom/find-in root (str "." class))) (boolean (on? state)))))

(defn- views-content [dispatch {:keys [snapshot named-views open-folders cloud-name]} tree]
  (list
   [:header.panel-header
    [:h2 "Views"]
    (dock/minimize-button dispatch :views)
    [:button.icon-button {:aria-label "Close" :on-click #(dispatch [:toggle-views-panel])} icons/close]]
   (display-section dispatch)
   (peeking-section dispatch)
   (view-options dispatch named-views)
   (kind-sections dispatch snapshot)
   [:section.visibility-section
    [:h3 "Folders"]
    [:ul.visibility-tree (folder-item dispatch snapshot open-folders cloud-name tree)]]
   (section dispatch {:class "windows-section" :heading "Windows" :open-key :window-list-open?}
            [:ul.visibility-list.window-list])
   (section dispatch {:class "ignored-section"
                      :heading "Ignored"
                      :title "Folders and files the cloud leaves out, each of which can be brought in, gray"
                      :open-key :ignored-open?
                      :event [:toggle-ignored-open]}
            [:ul.visibility-tree.ignored-list])
   (save-view-form dispatch)))

(defn- show-windows! [^js root dispatch windows]
  (let [kind-words {:web "Web page" :html "HTML" :markdown "Markdown" :notebook "Notebook" :pdf "PDF" :image "Image"}
        ^js section (dom/find-in root ".windows-section")
        ^js active (.-activeElement js/document)
        focused-window (when (and active (.contains section active)) (.getAttribute active "data-window"))]
    (dom/toggle-class! section "is-hidden" (empty? windows))
    (dom/replace-children!
     (dom/find-in section ".window-list")
     (for [{:keys [id kind hidden?] :as window} windows
           :let [title (windows-state/window-title window)]]
       [:li
        [:div.visibility-row {:class (when hidden? "is-off")}
         [:input.visibility-toggle (cond-> {:type "checkbox"
                                            :data-window id
                                            :aria-label (str "Show " title " in the cloud")
                                            :on-change (fn [_event] (dispatch [:toggle-window-shown id]))}
                                     (not hidden?) (assoc :checked true))]
         [:button.visibility-name.window-name {:type "button" :title "Fly to it" :on-click #(dispatch [:fly-to-window id])}
          title]
         [:span.visibility-count (get kind-words kind)]]]))
    (when focused-window
      (some-> (some #(when (= focused-window (.getAttribute ^js % "data-window")) %)
                    (array-seq (.querySelectorAll section "[data-window]")))
              .focus))))

(def ^:private reason-words
  {:git "Git" :cloud "CodeCloud" :type "Not read"})

(def ^:private reason-titles
  {:git "Git ignores it"
   :cloud "CodeCloud or the cloud file ignores it"
   :type "CodeCloud does not read this kind of file"})

(defn- entry-label
  "Its name inside an open folder, else its path."
  [path parent]
  (let [inner (subs path (count parent))]
    (if (ignored/folder-path? inner) (subs inner 0 (dec (count inner))) inner)))

(defn- ignored-rows [dispatch {:keys [ignored-listing open-ignored-folders shown-ignored] :as state} folder]
  (if-let [{:keys [entries more]} (get ignored-listing folder)]
    (concat
     (for [{:keys [path folder? reason]} entries
           :let [shown-by (ignored/shown-by shown-ignored path)
                 open? (contains? open-ignored-folders path)
                 label (entry-label path folder)]]
       [:li {:class (if folder? "tree-folder" "tree-page")}
        [:div.tree-row
         (when folder?
           [:button.tree-disclosure {:class (when open? "is-open")
                                     :data-ignored-disclosure path
                                     :aria-expanded (str open?)
                                     :aria-label (str (if open? "Close " "Open ") label)
                                     :on-click #(dispatch [:toggle-ignored-folder-open path])}
            icons/disclosure])
         [:label.visibility-row {:class (when-not shown-by "is-off") :title (get reason-titles reason)}
          [:input.visibility-toggle {:type "checkbox"
                                     :data-ignored path
                                     :aria-label (str "Show " label " in the cloud")
                                     :checked (some? shown-by)
                                     :disabled (= :folder shown-by)
                                     :on-change (fn [_event] (dispatch [:toggle-ignored-shown path]))}]
          [:span.visibility-name label]
          [:span.visibility-count (get reason-words reason)]]]
        (when (and folder? open?)
          [:ul.tree-children (ignored-rows dispatch state path)])])
     (cond
       (and (empty? entries) (= "" folder)) (list [:li.ignored-note "The cloud leaves nothing out."])
       (empty? entries) (list [:li.ignored-note "Nothing inside to show"])
       (pos? more) (list [:li.ignored-note (str "And " more " more")])))
    (list [:li.ignored-note "Reading…"])))

(def ^:private ignored-attributes ["data-ignored" "data-ignored-disclosure"])

(defn- show-ignored!
  "Keeps the focus, or puts it on `refocus`, an [attribute value]."
  [^js root dispatch {:keys [ignored-open?] :as state} refocus]
  (let [^js section (dom/find-in root ".ignored-section")
        ^js active (.-activeElement js/document)
        focused (or (when (and active (.contains section active))
                      (some (fn [attribute] (when (.hasAttribute active attribute) [attribute (.getAttribute active attribute)]))
                            ignored-attributes))
                    (when (some #{(first refocus)} ignored-attributes) refocus))]
    (dom/replace-children! (dom/find-in section ".ignored-list")
                           (when ignored-open? (ignored-rows dispatch state "")))
    (when-let [[attribute value] focused]
      (some-> (some #(when (= value (.getAttribute ^js % attribute)) %)
                    (array-seq (.querySelectorAll section (str "[" attribute "]"))))
              .focus))))

(defn- folders-by-path [tree]
  (into {} (map (juxt :path identity)) (tree-seq map? :folders tree)))

(defn- show-share!
  "`share` is :all, :none, or :some."
  [^js toggle share shown-count total-count]
  (let [^js row (.-parentNode toggle)]
    (set! (.-checked toggle) (= :all share))
    (set! (.-indeterminate toggle) (= :some share))
    (dom/set-text! (dom/find-in row ".visibility-count")
                   (if (= :all share) (str total-count) (str shown-count "/" total-count)))
    (dom/toggle-class! row "is-off" (= :none share))))

(defn- show-visibility! [^js root {:keys [snapshot view-filter visible-ids]} folders]
  (let [shown-count (fn [ids] (count (filter visible-ids ids)))
        show-group! (fn [^js toggle ids]
                      (show-share! toggle (visibility/shown-share visible-ids ids) (shown-count ids) (count ids)))]
    (doseq [^js toggle (array-seq (.querySelectorAll root "[data-page]"))]
      (let [shown? (contains? visible-ids (.getAttribute toggle "data-page"))]
        (set! (.-checked toggle) shown?)
        (dom/toggle-class! (.-parentNode toggle) "is-off" (not shown?))))
    (doseq [^js toggle (array-seq (.querySelectorAll root "[data-folder]"))]
      (show-group! toggle (:all-ids (get folders (.getAttribute toggle "data-folder")))))
    (doseq [^js toggle (array-seq (.querySelectorAll root "[data-language]"))]
      (show-group! toggle (visibility/pages-in-language snapshot (keyword (.getAttribute toggle "data-language")))))
    (doseq [^js button (array-seq (.querySelectorAll root "[data-view]"))]
      (let [view-label (.getAttribute button "data-view")
            on? (if (= "" view-label)
                  (not (visibility/filtering? view-filter))
                  (contains? (set (:active-views view-filter)) view-label))]
        (dom/toggle-class! button "is-on" on?)
        (.setAttribute button "aria-pressed" (str on?))))
    (some-> (dom/find-in root ".save-view")
            (dom/toggle-class! "is-hidden" (not (visibility/filtering? view-filter))))))

(defn- focused-control [^js root]
  (let [^js active (.-activeElement js/document)]
    (when (and active (.contains root active))
      (some (fn [attribute] (when (.hasAttribute active attribute) [attribute (.getAttribute active attribute)]))
            ["data-page" "data-folder" "data-language" "data-view" "data-section" "data-disclosure" "data-ignored"
             "data-ignored-disclosure"]))))

(defn- entry-at
  "{:page id}, {:folder path}, or nil."
  [^js target]
  (when-let [^js row (some-> target (.closest ".visibility-tree .visibility-row, .visibility-tree .tree-row"))]
    (when-let [^js toggle (.querySelector row "[data-page], [data-folder]")]
      (if (.hasAttribute toggle "data-page")
        {:page (.getAttribute toggle "data-page") :row row}
        {:folder (.getAttribute toggle "data-folder") :row row}))))

(defn- go-to-event [{:keys [page folder]}]
  (if page [:go-to-page page] [:go-to-folder folder]))

(defn- light-reachable!
  "While the inspect key is held."
  [reachable ^js row held?]
  (let [{^js lit :lit} @reachable
        ^js wanted (when held? row)]
    (when-not (identical? lit wanted)
      (some-> lit (dom/toggle-class! "is-reachable" false))
      (some-> wanted (dom/toggle-class! "is-reachable" true)))
    (reset! reachable {:row row :lit wanted})))

(defn- listen-for-entries!
  "A right-click opens a menu, and a click with the inspect key goes there."
  [^js root dispatch]
  (let [reachable (atom {:row nil :lit nil})
        row-of (fn [^js event] (:row (entry-at (.-target event))))
        follow-key! (fn [^js event] (light-reachable! reachable (:row @reachable) (typing/inspect-key? event)))]
    (.addEventListener root "contextmenu"
                       (fn [^js event]
                         (when-let [{:keys [page folder]} (entry-at (.-target event))]
                           (.preventDefault event)
                           (dispatch [:open-menu (cond-> {:from :views :x (.-clientX event) :y (.-clientY event)}
                                                   page (assoc :kind :page :id page)
                                                   folder (assoc :kind :folder :path folder))]))))
    ;; Before the row's box sees it, so the click goes there and doesn't hide
    ;; it.
    (.addEventListener root "click"
                       (fn [^js event]
                         (when (typing/inspect-key? event)
                           (when-let [entry (entry-at (.-target event))]
                             (.preventDefault event)
                             (.stopPropagation event)
                             (dispatch (go-to-event entry)))))
                       true)
    (.addEventListener root "pointermove" #(light-reachable! reachable (row-of %) (typing/inspect-key? %)))
    (.addEventListener root "pointerleave" #(light-reachable! reachable nil false))
    ;; The key can change while the pointer rests, even while the panel has
    ;; the keyboard.
    (.addEventListener js/window "keydown" follow-key! true)
    (.addEventListener js/window "keyup" follow-key! true)
    (.addEventListener js/window "blur" #(light-reachable! reachable (:row @reachable) false))))

(defn- rebuild!
  "Keeps the scroll and the focus."
  [^js root dispatch state tree]
  (let [scroll (.-scrollTop root)
        [attribute value] (focused-control root)]
    (dom/replace-children! root (views-content dispatch state tree))
    (set! (.-scrollTop root) scroll)
    (when attribute
      (some-> (some #(when (= value (.getAttribute ^js % attribute)) %)
                    (array-seq (.querySelectorAll root (str "[" attribute "]"))))
              .focus))))

(def panel
  {:id :views
   :mount (fn [dispatch]
            (let [root (dom/element [:aside.hud-views {:aria-label "Views"}])]
              (typing/keep-used-keys! root)
              (listen-for-entries! root dispatch)
              {:root root}))
   :update (fn [{:keys [root dispatch shown]}
                {:keys [views-open? snapshot named-views open-folders cloud-name visible-ids view-filter windows] :as state}]
             (dom/toggle-class! root "is-open" views-open?)
             (when (and views-open? snapshot)
               (let [build-key [snapshot named-views open-folders cloud-name]
                     rebuilding? (not= build-key (:built @shown))
                     ;; This box brings in pages and so rebuilds the panel,
                     ;; which gives the focus back once the list is filled.
                     refocus (when rebuilding? (focused-control root))]
                 (when rebuilding?
                   (let [{:keys [built tree]} @shown
                         tree (if (identical? snapshot (first built)) tree (visibility/folder-tree snapshot))]
                     (reset! shown {:built build-key :tree tree})
                     (rebuild! root dispatch state tree)))
                 (dom/on-change! shown :windows windows #(show-windows! root dispatch windows))
                 (dom/on-change! shown :ignored
                                 (select-keys state [:ignored-open? :ignored-listing :open-ignored-folders :shown-ignored])
                                 #(show-ignored! root dispatch state refocus))
                 (dom/on-change! shown :visible [visible-ids view-filter]
                                 #(show-visibility! root state (folders-by-path (:tree @shown))))
                 (show-sections! root state)
                 (show-switches! root state))))})
