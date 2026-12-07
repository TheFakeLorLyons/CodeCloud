(ns codecloud.render.hud.views
  "The Views panel: display switches, named views, filters by language,
  file type, and folder, windows shown, and what the cloud leaves out. The tree is built once per snapshot, keeping focus and scroll. A file
  or folder of the tree goes to its place in the cloud from its right-click
  menu, or at a click with the inspect key held, which lights its name."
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

(defn- view-options [dispatch named-views]
  [:section.views-section
   [:button.view-option {:data-view "" :on-click #(dispatch [:clear-filter])} "Everything"]
   (for [view-label (sort (keys named-views))]
     [:button.view-option {:data-view view-label :on-click #(dispatch [:toggle-view view-label])}
      view-label])])

(defn- toggle-row [attribute value label on-toggle]
  [:label.visibility-row
   [:input.visibility-toggle {:type "checkbox" attribute value :on-change (fn [_event] (on-toggle))}]
   [:span.visibility-name label]
   [:span.visibility-count]])

(defn- kind-section [dispatch heading kind-ids]
  [:section.visibility-section
   [:h3 heading]
   [:ul.visibility-list
    (for [kind-id kind-ids]
      [:li (toggle-row :data-language (name kind-id) (:label (catalog/language kind-id))
                       #(dispatch [:toggle-language kind-id]))])]])

(defn- kind-sections
  "One box per language present, when the cloud holds several, and one per
  file type present, which hide pages as languages do."
  [dispatch snapshot]
  (let [{file-types true languages false} (->> (vals (:namespaces snapshot))
                                               (map page/language-of)
                                               distinct
                                               (sort-by (comp :label catalog/language))
                                               (group-by catalog/file-type?))]
    (list (when (> (count languages) 1) (kind-section dispatch "Languages" languages))
          (when (seq file-types) (kind-section dispatch "File types" file-types)))))

(defn- page-item [dispatch snapshot namespace-id]
  [:li.tree-page
   (toggle-row :data-page namespace-id (:leaf (scene/label-parts (get-in snapshot [:namespaces namespace-id])))
               #(dispatch [:toggle-page namespace-id]))])

(defn- folder-item
  "A folder's row, with its subfolders and pages below it while open."
  [dispatch snapshot open-folders cloud-name {:keys [path page-ids folders]}]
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

(defn- display-section
  "Switches for how pages read, how much the title says, how the toolbars
  show, and whether the inspector shows."
  [dispatch]
  [:section.views-switches.display-section
   [:h3 "HUD appearance"]
   [:label.visibility-row
    [:input.names-only-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-display-mode]))}]
    [:span.visibility-name "Show names only (N)"]]
   [:label.visibility-row
    [:input.title-summary-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-title-summary]))}]
    [:span.visibility-name "Hide totals and hidden folders"]]
   [:label.visibility-row
    [:input.toolbar-colors-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-toolbar-colors]))}]
    [:span.visibility-name "Color the toolbar's icons"]]
   [:label.visibility-row {:title "Hides the toolbar, the cloud's name, and the timeline until the pointer reaches their edge"}
    [:input.auto-hide-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-auto-hide-bars]))}]
    [:span.visibility-name "Auto-hide the toolbars (T)"]]
   [:label.visibility-row {:title "Keeps the details of the page or folder brought closer from showing at all"}
    [:input.hide-inspector-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-inspector-hidden]))}]
    [:span.visibility-name "Hide the inspector (I)"]]])

(defn- peeking-section
  "The switch for previewing definitions while the inspect key is held."
  [dispatch]
  (let [key-name (if (typing/mac?) "Cmd" "Ctrl")]
    [:section.views-switches.peeking-section
     [:h3 "Code peeking"]
     [:label.visibility-row {:title (str "Holding " key-name " over a name previews its definition at the pointer, "
                                         "and the wheel scrolls through its file, except over a cell of the grid, "
                                         "where it zooms the cell. "
                                         key-name "-click goes to the definition either way.")}
      [:input.definition-preview-toggle {:type "checkbox" :on-change (fn [_event] (dispatch [:toggle-definition-preview]))}]
      [:span.visibility-name (str "Preview definitions while " key-name " is held")]]]))

(defn- show-peeking!
  "Checks the preview switch in place."
  [^js root state]
  (when-let [^js preview-toggle (dom/find-in root ".definition-preview-toggle")]
    (set! (.-checked preview-toggle) (display-settings/definition-preview? state))))

(defn- show-display!
  "Checks the display switches in place, so a toggled box keeps focus."
  [^js root {:keys [display-mode title-summary-hidden? auto-hide-bars? settings] :as state}]
  (when-let [^js names-toggle (dom/find-in root ".names-only-toggle")]
    (set! (.-checked names-toggle) (= :names display-mode)))
  (when-let [^js summary-toggle (dom/find-in root ".title-summary-toggle")]
    (set! (.-checked summary-toggle) (true? title-summary-hidden?)))
  (when-let [^js colors-toggle (dom/find-in root ".toolbar-colors-toggle")]
    (set! (.-checked colors-toggle) (not= :plain (:toolbar-colors settings))))
  (when-let [^js auto-hide-toggle (dom/find-in root ".auto-hide-toggle")]
    (set! (.-checked auto-hide-toggle) (true? auto-hide-bars?)))
  (when-let [^js inspector-toggle (dom/find-in root ".hide-inspector-toggle")]
    (set! (.-checked inspector-toggle) (true? (:inspector-hidden? state))))
  (show-peeking! root state))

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
   [:section.visibility-section.windows-section
    [:h3 "Windows"]
    [:ul.visibility-list.window-list]]
   [:section.visibility-section.ignored-section
    [:h3
     [:button.ignored-heading {:type "button"
                               :aria-expanded "false"
                               :title "Folders and files the cloud leaves out, each of which can be brought in, gray"
                               :on-click #(dispatch [:toggle-ignored-open])}
      icons/disclosure
      [:span "Ignored"]]]
    [:ul.visibility-tree.ignored-list]]
   (save-view-form dispatch)))

(defn- show-windows!
  "Lists the open windows, each with a box showing it in the cloud or
  hiding it there and a name flown to by a click, keeping the focus on
  the box it was on."
  [^js root dispatch windows]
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
  "What an entry reads as, its name inside an open folder, else its path
  from the cloud's folder, a folder's without its closing slash."
  [path parent]
  (let [inner (subs path (count parent))]
    (if (ignored/folder-path? inner) (subs inner 0 (dec (count inner))) inner)))

(defn- ignored-rows
  "Rows for what `folder` holds that the cloud leaves out, each open
  folder's rows beneath it, a box bringing each into the cloud."
  [dispatch {:keys [ignored-listing open-ignored-folders shown-ignored] :as state} folder]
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
  "Opens or closes the list of what the cloud leaves out and fills it,
  keeping focus where it was or on `refocus`, the [attribute value] of the
  control focused before the rebuild."
  [^js root dispatch {:keys [ignored-open?] :as state} refocus]
  (let [^js section (dom/find-in root ".ignored-section")
        ^js heading (dom/find-in section ".ignored-heading")
        ^js active (.-activeElement js/document)
        focused (or (when (and active (.contains section active))
                      (some (fn [attribute] (when (.hasAttribute active attribute) [attribute (.getAttribute active attribute)]))
                            ignored-attributes))
                    (when (some #{(first refocus)} ignored-attributes) refocus))]
    (dom/toggle-class! heading "is-open" ignored-open?)
    (.setAttribute heading "aria-expanded" (str (true? ignored-open?)))
    (dom/replace-children! (dom/find-in section ".ignored-list")
                           (when ignored-open? (ignored-rows dispatch state "")))
    (when-let [[attribute value] focused]
      (some-> (some #(when (= value (.getAttribute ^js % attribute)) %)
                    (array-seq (.querySelectorAll section (str "[" attribute "]"))))
              .focus))))

(defn- folders-by-path [tree]
  (into {} (map (juxt :path identity)) (tree-seq map? :folders tree)))

(defn- show-share!
  "Checks a box for :all, clears it for :none, and marks it mixed for
  :some, with the shown and total counts beside it."
  [^js toggle share shown-count total-count]
  (let [^js row (.-parentNode toggle)]
    (set! (.-checked toggle) (= :all share))
    (set! (.-indeterminate toggle) (= :some share))
    (dom/set-text! (dom/find-in row ".visibility-count")
                   (if (= :all share) (str total-count) (str shown-count "/" total-count)))
    (dom/toggle-class! row "is-off" (= :none share))))

(defn- show-visibility!
  "Brings every box, count, and view button in line with what shows."
  [^js root {:keys [snapshot view-filter visible-ids]} folders]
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
            ["data-page" "data-folder" "data-language" "data-view" "data-disclosure" "data-ignored"
             "data-ignored-disclosure"]))))

(defn- entry-at
  "{:page id} or {:folder path} of the tree's row under `target`, or nil
  off the files and folders."
  [^js target]
  (when-let [^js row (some-> target (.closest ".visibility-tree .visibility-row, .visibility-tree .tree-row"))]
    (when-let [^js toggle (.querySelector row "[data-page], [data-folder]")]
      (if (.hasAttribute toggle "data-page")
        {:page (.getAttribute toggle "data-page") :row row}
        {:folder (.getAttribute toggle "data-folder") :row row}))))

(defn- go-to-event [{:keys [page folder]}]
  (if page [:go-to-page page] [:go-to-folder folder]))

(defn- light-reachable!
  "Lights the name of the row under the pointer while the inspect key is
  held, as a name in code lights, and puts out the one lit before."
  [reachable ^js row held?]
  (let [{^js lit :lit} @reachable
        ^js wanted (when held? row)]
    (when-not (identical? lit wanted)
      (some-> lit (dom/toggle-class! "is-reachable" false))
      (some-> wanted (dom/toggle-class! "is-reachable" true)))
    (reset! reachable {:row row :lit wanted})))

(defn- listen-for-entries!
  "Opens the menu of a file or folder right-clicked in the tree, goes to
  one clicked with the inspect key held, and lights the name under the
  pointer while that key is held."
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
    ;; Caught before the row's box sees it, so the click goes to the page
    ;; or folder instead of showing or hiding it.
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
    ;; Pressing or letting go of the key while the pointer rests counts too,
    ;; even while the keyboard is in the panel, which keeps its keys.
    (.addEventListener js/window "keydown" follow-key! true)
    (.addEventListener js/window "keyup" follow-key! true)
    (.addEventListener js/window "blur" #(light-reachable! reachable (:row @reachable) false))))

(defn- rebuild!
  "Builds the panel again, keeping its scroll and the focused control."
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
              ;; Typing a view's name must not reach the cloud's keys.
              (.addEventListener root "keydown" (fn [^js event] (.stopPropagation event)))
              (listen-for-entries! root dispatch)
              {:root root :dispatch dispatch :built (atom nil) :tree (atom nil) :shown (atom nil) :listed-windows (atom nil)
               :listed-ignored (atom nil)}))
   :update (fn [{:keys [root dispatch built tree shown listed-windows listed-ignored]}
                {:keys [views-open? snapshot named-views open-folders cloud-name visible-ids view-filter windows] :as state}]
             (dom/toggle-class! root "is-open" views-open?)
             (when (and views-open? snapshot)
               (let [build-key [snapshot named-views open-folders cloud-name]
                     ;; A box in the list of what the cloud leaves out
                     ;; brings in pages, which builds the panel again, so
                     ;; its focus comes back once the list is filled.
                     refocus (when (not= build-key @built) (focused-control root))]
                 (when (not= build-key @built)
                   (when-not (identical? snapshot (first @built))
                     (let [folder-tree (visibility/folder-tree snapshot)]
                       (reset! tree {:root folder-tree :by-path (folders-by-path folder-tree)})))
                   (reset! built build-key)
                   (reset! shown nil)
                   (reset! listed-windows nil)
                   (reset! listed-ignored nil)
                   (rebuild! root dispatch state (:root @tree)))
                 (when (not= windows @listed-windows)
                   (reset! listed-windows windows)
                   (show-windows! root dispatch windows))
                 (let [ignored-key (select-keys state [:ignored-open? :ignored-listing :open-ignored-folders :shown-ignored])]
                   (when (not= ignored-key @listed-ignored)
                     (reset! listed-ignored ignored-key)
                     (show-ignored! root dispatch state refocus)))
                 (when (not= [visible-ids view-filter] @shown)
                   (reset! shown [visible-ids view-filter])
                   (show-visibility! root state (:by-path @tree)))
                 (show-display! root state))))})
