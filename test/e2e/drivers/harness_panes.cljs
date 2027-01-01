(ns harness-panes
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- blur! [page]
  (dom/evaluate page "() => document.activeElement && document.activeElement.blur()"))

(defn- press! [page key-name]
  (p/do (blur! page) (.press (.-keyboard page) key-name)))

(def ^:private closed-width
  "Of a toolbar button, in pixels."
  38)

(defn- opened? [page button]
  (p/let [{:keys [width]} (dom/box page button)]
    (> width (* 2 closed-width))))

(defn- closed? [page button]
  (p/let [{:keys [width]} (dom/box page button)]
    (= closed-width width)))

(defn- toolbar-buttons [page]
  (p/let [matching (fn [condition]
                     (p/let [found (dom/evaluate page "condition => [...document.querySelectorAll('.hud-toolbar .icon-button')]
                                                         .filter(button => button.matches(condition)).map(button => button.dataset.icon)"
                                                 condition)]
                       (vec found)))
          _ (.hover (.locator page ".views-button"))
          swelled (wait/until #(opened? page ".views-button") 3000)
          words (dom/texts page ".views-button .tool-label > *")
          titled (matching "[title]")
          _ (harness/dispatch! page [:hide-folder "dev"])
          _ (dom/click! page ".views-button")
          _ (harness/state-becomes! page [:open-panes :views] some?)
          lit (matching ".is-active")
          _ (.move (.-mouse page) 640 600)
          ;; Without letting go of the focus first, as a person wouldn't.
          _ (.press (.-keyboard page) "v")
          _ (harness/state-becomes! page [:open-panes :views] nil?)
          shrunk (wait/until #(closed? page ".views-button") 3000)
          still-lit (matching ".is-active")
          ringed (matching ":focus-visible")
          _ (harness/dispatch! page [:clear-filter])
          _ (.hover (.locator page ".whole-cloud-button"))
          _ (wait/until #(opened? page ".whole-cloud-button") 3000)
          {:keys [x y]} (wait/until #(p/let [before (dom/box page ".whole-cloud-button")
                                             _ (wait/pause 100)
                                             after (dom/box page ".whole-cloud-button")]
                                       (when (= before after) after))
                                    3000)
          ;; Each button takes the pointer 4 pixels beyond its edge.
          _ (.move (.-mouse page) (- x 5) (+ y 19))
          _ (wait/until #(closed? page ".whole-cloud-button") 3000)
          next-one (matching ":hover")
          _ (.move (.-mouse page) 640 600)]
    (check! "a toolbar button opens to its name and key under the pointer, and has no tooltip"
            (and swelled (= ["Views" "V"] (vec words)) (empty? titled)) [words titled])
    (check! "it is lit while its pane is open, and not for the filter that stays on, nor for a key pressed after a click"
            (and shrunk (= [["views"] [] []] [lit still-lit ringed])) [lit still-lit ringed])
    (check! "the pointer goes from a long name to the next button, and not past it" (= ["environment"] next-one) next-one)))

(defn- views-tree [page]
  (p/let [_ (dom/click! page ".views-button")
          opened (harness/state-becomes! page [:open-panes :views] some?)
          folders (wait/until #(p/let [found (dom/count-of page ".hud-views .tree-folder")] (when (pos? found) found)) 5000)
          _ (dom/click! page ".hud-views .tree-disclosure[data-disclosure='src']")
          _ (wait/until #(dom/present? page ".hud-views .tree-disclosure[data-disclosure='src/orchard']") 5000)
          _ (dom/click! page ".hud-views .tree-disclosure[data-disclosure='src/orchard']")
          pages-shown (wait/until #(p/let [found (dom/count-of page ".hud-views .tree-page")] (when (pos? found) found)) 5000)
          before (harness/state-at page [:visible-ids])
          _ (.uncheck (.locator page ".hud-views .visibility-toggle[data-folder='dev']"))
          fewer (harness/state-becomes! page [:visible-ids] #(< (count %) (count before)))
          chip (wait/until #(dom/visible? page ".hud-title .filter-chip") 5000)
          offered (wait/until #(dom/visible? page ".hud-views .save-view input") 5000)
          _ (when offered
              (p/do (.fill (.locator page ".hud-views .save-view input") "without dev")
                    (.press (.locator page ".hud-views .save-view input") "Enter")))
          saved (wait/until #(p/let [types (harness/sent page)] (some #{:view/save-view} types)) 5000)
          _ (dom/click-text! page ".hud-views .view-option" "Everything")
          all-back (harness/state-becomes! page [:visible-ids] #(= (count %) (count before)))]
    (check! "the Views button opens the Views pane" (some? opened))
    (check! "the pane lists the cloud's folders" (some? folders) folders)
    (check! "a folder opens to list its pages" (some? pages-shown) pages-shown)
    (check! "unchecking a folder hides its pages from the cloud" (= (dec (count before)) (count fewer)) [(count before) (count fewer)])
    (check! "the title shows that a filter is on" chip)
    (check! "a filter saves as a view under the name typed" (and offered (some? saved)))
    (check! "Everything shows every page again" (= (count before) (count all-back)))))

(defn- menu-items-of [page row]
  (p/let [_ (.click row #js {:button "right"})]
    (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")] (when (seq found) found)) 5000)))

(defn- flown-to!
  "[x y half-width half-height] once the flight ends."
  [page namespace-id]
  (p/let [_ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)]
    (harness/screen-of page namespace-id)))

(defn- going-to [page]
  (p/let [row-of #(.locator page (str ".hud-views .visibility-row:has([" %1 "='" %2 "'])"))
          trail-before (harness/state-at page [:jump-trail :at])
          page-items (menu-items-of page (row-of "data-page" "orchard.soil"))
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Go to it in the cloud")
          soil (flown-to! page "orchard.soil")
          folder-items (menu-items-of page (row-of "data-folder" "src/orchard"))
          _ (.press (.-keyboard page) "Escape")
          _ (wait/until #(p/let [open (dom/present? page ".hud-menu.is-open")] (not open)) 3000)
          before (harness/state-at page [:visible-ids])
          _ (.uncheck (.locator page ".hud-views .visibility-toggle[data-page='orchard.bees']"))
          _ (harness/state-becomes! page [:visible-ids] #(not (contains? % "orchard.bees")))
          bees-row (row-of "data-page" "orchard.bees")
          box (.boundingBox bees-row)
          point [(+ (.-x box) 40) (+ (.-y box) (/ (.-height box) 2))]
          _ (.move (.-mouse page) (first point) (second point))
          _ (.down (.-keyboard page) "Control")
          lit (wait/until #(p/let [classes (.getAttribute bees-row "class")]
                             (string/includes? (str classes) "is-reachable"))
                          3000)
          _ (.up (.-keyboard page) "Control")
          put-out (wait/until #(p/let [classes (.getAttribute bees-row "class")]
                                 (not (string/includes? (str classes) "is-reachable")))
                              3000)
          _ (harness/click-holding! page point ["Control"])
          bees (flown-to! page "orchard.bees")
          revealed (harness/state-becomes! page [:visible-ids] #(contains? % "orchard.bees"))
          _ (.uncheck (.locator page ".hud-views .visibility-toggle[data-folder='dev']"))
          _ (harness/state-becomes! page [:visible-ids] #(< (count %) (count before)))
          dev-box (.boundingBox (row-of "data-folder" "dev"))
          _ (harness/click-holding! page [(+ (.-x dev-box) 30) (+ (.-y dev-box) (/ (.-height dev-box) 2))] ["Control"])
          dev-flight (wait/until #(harness/flying? page) 3000 50)
          dev-shown (harness/state-becomes! page [:visible-ids] #(= (count before) (count %)))
          _ (harness/still! page)
          trail-after (harness/state-at page [:jump-trail :at])
          _ (harness/dispatch! page [:go-back])
          _ (harness/still! page)
          bees-back (harness/screen-of page "orchard.bees")
          _ (harness/dispatch! page [:go-back])
          _ (harness/still! page)
          soil-back (harness/screen-of page "orchard.soil")
          _ (harness/dispatch! page [:go-forward])
          _ (harness/still! page)
          bees-forward (harness/screen-of page "orchard.bees")
          _ (dom/click-text! page ".hud-views .view-option" "Everything")]
    (check! "a file's menu in the Views pane offers to go to it first"
            (string/includes? (str (first page-items)) "Go to it in the cloud") page-items)
    (check! "which flies to its page" (and soil (harness/near-center? soil)) soil)
    (check! "a folder's menu there offers it too"
            (string/includes? (str (first folder-items)) "Go to it in the cloud") folder-items)
    (check! "holding Ctrl over a file lights its name" lit)
    (check! "and letting go puts it out" put-out)
    (check! "Ctrl+click on a hidden file shows its page" (contains? revealed "orchard.bees"))
    (check! "and flies to it" (and bees (harness/near-center? bees)) bees)
    (check! "Ctrl+click on a hidden folder shows its pages and frames it" (and dev-flight (= (count before) (count dev-shown)))
            [(count before) (count dev-shown)])
    (check! "each file and folder gone to joins the trail of jumps" (= 3 (- trail-after trail-before)) [trail-before trail-after])
    (check! "a step back from the folder returns to the view it left" (and bees-back (harness/near-center? bees-back)) bees-back)
    (check! "and another to the view the file before it left" (and soil-back (harness/near-center? soil-back)) soil-back)
    (check! "a step forward goes to the file again" (and bees-forward (harness/near-center? bees-forward)) bees-forward)))

(defn- flying-after-everything
  "Everything refits the cloud a moment later, unless a flight sets off first."
  [page]
  (p/let [before (harness/state-at page [:visible-ids])
          _ (.uncheck (.locator page ".hud-views .visibility-toggle[data-folder='dev']"))
          _ (harness/state-becomes! page [:visible-ids] #(< (count %) (count before)))
          _ (dom/click-text! page ".hud-views .view-option" "Everything")
          _ (harness/dispatch! page [:go-to-page "orchard.soil"])
          ;; Longer than the moment a refit waits.
          _ (wait/pause 1500)
          _ (harness/still! page)
          soil (harness/screen-of page "orchard.soil")]
    (check! "a flight asked for just after Everything keeps its page in the middle"
            (and soil (harness/near-center? soil)) soil)))

(defn- switches [page]
  (p/let [_ (.check (.locator page ".hud-views .names-only-toggle"))
          names (harness/state-becomes! page [:display-mode] #(= :names %))
          _ (.uncheck (.locator page ".hud-views .names-only-toggle"))
          _ (harness/state-becomes! page [:display-mode] #(= :code %))
          _ (.check (.locator page ".hud-views .title-summary-toggle"))
          summary-hidden (harness/state-becomes! page [:title-summary-hidden?] true?)
          _ (.uncheck (.locator page ".hud-views .title-summary-toggle"))
          _ (.check (.locator page ".hud-views .hide-lines-toggle"))
          lines-hidden (harness/state-becomes! page [:lines-hidden?] true?)
          _ (press! page "l")
          lines-back (harness/state-becomes! page [:lines-hidden?] false?)
          colors-before (harness/state-at page [:settings :toolbar-colors])
          _ (.click (.locator page ".hud-views .toolbar-colors-toggle"))
          colors-after (harness/state-becomes! page [:settings :toolbar-colors] #(not= colors-before %))
          _ (.click (.locator page ".hud-views .toolbar-colors-toggle"))
          _ (.uncheck (.locator page ".hud-views .definition-preview-toggle"))
          previews-off (harness/state-becomes! page [:settings :definition-preview?] false?)
          _ (.check (.locator page ".hud-views .definition-preview-toggle"))
          zoom-controls (dom/count-of page ".hud-views .zoom-control")]
    (check! "Show names only shows the names" (= :names names) names)
    (check! "Hide totals and hidden folders hides them" (true? summary-hidden))
    (check! "Hide the dependency lines hides them, and L brings them back" (and (true? lines-hidden) (false? lines-back)))
    (check! "Color the toolbar's icons switches their colors" (not= colors-before colors-after) [colors-before colors-after])
    (check! "Preview definitions turns previews off" (false? previews-off))
    (check! "the Views pane keeps no zoom of its own" (zero? zoom-controls) zoom-controls)))

(defn- boxes [page]
  (p/let [selectors [".hud-toolbar" ".hud-dock" ".hud-title" ".hud-repl"]
          found (p/all (mapv #(dom/box page %) selectors))]
    (zipmap selectors found)))

(defn- mirrored? [one other]
  (let [view-width 1280
        near? #(< (js/Math.abs (- %1 %2)) 1)]
    (and one other
         (near? (:width one) (:width other))
         (near? (:y one) (:y other))
         (near? (:x one) (- view-width (:x other) (:width other))))))

(defn- flipping [page]
  (p/let [toggle (.locator page ".hud-views .flip-ui-toggle")
          flip! (fn [flipped?]
                  (p/do (if flipped? (.check toggle) (.uncheck toggle))
                        (wait/until #(p/let [now (dom/has-class? page ".hud" "is-flipped")] (= flipped? now)) 3000)))
          _ (harness/dispatch! page [:toggle-repl])
          ;; It slides up as it opens.
          _ (wait/until #(dom/evaluate page "() => { const pane = document.querySelector('.hud-repl.is-open');
                                                     return !!pane && pane.getBoundingClientRect().top === pane.offsetTop; }")
                        5000)
          _ (harness/still! page)
          page-before (harness/screen-of page "orchard.soil")
          before (boxes page)
          _ (flip! true)
          flipped (boxes page)
          page-after (harness/screen-of page "orchard.soil")
          {:keys [x y width]} (get flipped ".hud-dock")
          mouse (.-mouse page)
          _ (.move mouse (+ x width 4) (+ y 200))
          _ (.down mouse)
          _ (.move mouse (+ x width 84) (+ y 200) #js {:steps 4})
          _ (.up mouse)
          widened (harness/state-becomes! page [:left-dock :width] #(not= 360 %))
          _ (harness/dispatch! page [:save-repl-geometry {:left 700 :top 300 :width 400 :height 220}])
          _ (wait/until #(p/let [box (dom/box page ".hud-repl")] (= 700 (:x box))) 3000)
          _ (harness/dispatch! page [:frame-all])
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          dock-edge (p/let [box (dom/box page ".hud-dock")] (+ (:x box) (:width box)))
          visible-ids (harness/state-at page [:visible-ids])
          places (p/all (mapv #(harness/screen-of page %) visible-ids))
          leftmost (reduce min (map (fn [[center-x _ half-width]] (- center-x half-width)) places))
          _ (flip! false)
          back (boxes page)
          _ (flip! true)
          again (boxes page)
          _ (flip! false)
          _ (harness/dispatch! page [:toggle-repl])]
    (doseq [[selector box] before]
      (check! (str "Flip the UI to the left mirrors " selector) (mirrored? box (get flipped selector)) [box (get flipped selector)]))
    (check! "and the cloud stays put" (= page-before page-after) [page-before page-after])
    (check! "the dock's inner edge widens it on the left too" (= 440 widened) widened)
    (check! "everything is framed beside a dock on the left" (> leftmost dock-edge) [leftmost dock-edge])
    (check! "flipping back finds the right side as it was" (= before back) [before back])
    (check! "and the left side keeps what was changed there"
            (= [440 700] [(:width (get again ".hud-dock")) (:x (get again ".hud-repl"))]) again)))

(defn- uncovered?
  "A click at its middle reaches it."
  [page selector]
  (dom/evaluate page "selector => { const found = document.querySelector(selector);
                                    if (!found) return false;
                                    const box = found.getBoundingClientRect();
                                    return found.contains(document.elementFromPoint(box.x + box.width / 2, box.y + box.height / 2)); }"
                selector))

(defn- searching-over-a-pane [page]
  (p/let [views-open (harness/state-at page [:open-panes :views])
          _ (press! page "/")
          _ (harness/state-becomes! page [:search :open?] true?)
          _ (.type (.-keyboard page) "orchard")
          parts [".search-input" ".search-option" ".search-summary"]
          reached (p/all (mapv (fn [part] (wait/until #(uncovered? page part) 3000)) parts))
          _ (.press (.-keyboard page) "Escape")
          _ (harness/state-becomes! page [:search :open?] false?)
          still-open (harness/state-at page [:open-panes :views])]
    (check! "the search opens above an open pane" (and views-open (every? true? reached)) (zipmap parts reached))
    (check! "Escape closes it and leaves the pane open" (some? still-open))))

(defn- closing-sections [page]
  (p/let [heading ".hud-views [data-section='appearance-open?']"
          folder ".hud-views .tree-disclosure[data-disclosure='src/orchard']"
          switch-seen? #(dom/visible? page ".hud-views .names-only-toggle")
          switch-hidden? #(p/let [seen (switch-seen?)] (not seen))
          open-at-first (switch-seen?)
          _ (dom/click! page heading)
          closed (wait/until switch-hidden? 3000)
          ;; Opening or closing a folder builds the pane again.
          _ (dom/click! page folder)
          _ (wait/until #(p/let [found (dom/count-of page ".hud-views .tree-page")] (zero? found)) 3000)
          still-closed (switch-hidden?)
          _ (dom/click! page folder)
          _ (dom/click! page heading)
          open-again (wait/until switch-seen? 3000)]
    (check! "a section of the Views pane closes from its heading" (and open-at-first closed))
    (check! "stays closed when the pane is built again" still-closed)
    (check! "and opens from it" open-again)))

(defn- toggling-by-key [page letter pane]
  (p/let [open? #(p/let [found (harness/state-at page [:open-panes pane])] (some? found))
          before (open?)
          _ (press! page letter)
          turned (wait/until #(p/let [now (open?)] (not= before now)) 5000)
          _ (press! page letter)
          back (wait/until #(p/let [now (open?)] (= before now)) 5000)]
    (check! (str (string/upper-case letter) " opens and closes the pane of its own") (and turned back) [pane before turned back])))

(defn- held! [page letter]
  (p/let [_ (blur! page)
          ^js keyboard (.-keyboard page)
          _ (.down keyboard letter)
          _ (.down keyboard letter)
          _ (.down keyboard letter)]
    (.up keyboard letter)))

(defn- toolbar-keys
  "Of the buttons that open no pane."
  [page]
  (p/let [first-sky (harness/state-at page [:sky-mode])
          _ (press! page "e")
          next-sky (harness/state-becomes! page [:sky-mode] #(not= first-sky %))
          _ (harness/dispatch! page [:choose-sky-mode first-sky])
          _ (held! page "e")
          held-sky (harness/state-at page [:sky-mode])
          _ (harness/dispatch! page [:choose-sky-mode first-sky])
          _ (press! page "w")
          menu-open (harness/state-becomes! page [:windows-menu-open?] true?)
          ready (wait/until #(dom/evaluate page "() => document.activeElement.id === 'codecloud-window-address'") 5000)
          _ (.type (.-keyboard page) "wen")
          typed (dom/evaluate page "() => document.querySelector('.windows-address-form input').value")
          still-open (harness/state-at page [:windows-menu-open?])
          _ (.press (.-keyboard page) "Escape")
          ;; With no frame between.
          _ (.press (.-keyboard page) "?")
          legend-open? (harness/state-at page [:legend-open?])
          _ (press! page "?")
          menu-closed (harness/state-becomes! page [:windows-menu-open?] false?)
          _ (held! page "n")
          new-files (p/then (harness/sent page) #(count (filter #{:view/new-file} %)))]
    (check! "E goes to the next environment, once however long it is held"
            (and (some? next-sky) (= next-sky held-sky)) [first-sky next-sky held-sky])
    (check! "W opens the windows menu, whose address takes the letters" (and menu-open ready still-open (= "wen" typed))
            [menu-open ready still-open typed])
    (check! "Esc closes it, and the cloud's keys work again at once" (and (false? menu-closed) legend-open?) [menu-closed legend-open?])
    (check! "N asks for a new file, once however long it is held" (= 1 new-files) new-files)))

(defn- hiding-bars [page]
  (p/let [_ (press! page "h")
          hiding (harness/state-becomes! page [:auto-hide-bars?] true?)
          marked (wait/until #(dom/has-class? page ".hud" "is-auto-hiding") 3000)
          ;; The toolbar comes back at the top edge.
          _ (.move (.-mouse page) 640 4)
          _ (.hover (.locator page ".sky-button"))
          menu-reached (wait/until #(uncovered? page ".sky-menu .sky-choice") 3000)
          _ (press! page "h")
          shown (harness/state-becomes! page [:auto-hide-bars?] false?)]
    (check! "H auto-hides the toolbars" (and (true? hiding) marked))
    (check! "the environments still open above an open pane" menu-reached)
    (check! "H again keeps them" (false? shown))))

(defn- arranging [page]
  (p/let [_ (press! page "a")
          opened (harness/state-becomes! page [:open-panes :arrange] some?)
          _ (dom/click-text! page ".hud-arrange .option" "Most used")
          arranged (harness/state-becomes! page [:arrangement] #(= :references %))
          spread-before (harness/state-at page [:spread])
          _ (press! page "]")
          wider (harness/state-becomes! page [:spread] #(> % spread-before))
          layers-before (harness/state-at page [:active-layers])
          _ (.click (.first (.locator page ".hud-arrange .layer-toggle")))
          layers-after (harness/state-becomes! page [:active-layers] #(not= layers-before %))
          views-box (dom/box page ".hud-views")
          arrange-box (dom/box page ".hud-arrange")
          _ (dom/click! page ".hud-arrange .reset-arrangement-button")
          reset (harness/state-becomes! page [:arrangement] #(= :folders %))
          spread-reset (harness/state-at page [:spread])]
    (check! "A opens the Arrange pane" (some? opened))
    (check! "an arrangement places the pages by its measure" (= :references arranged) arranged)
    (check! "] spreads the pages" (> wider spread-before) [spread-before wider])
    (check! "a color layer's switch changes the layers" (not= layers-before layers-after))
    (check! "the dock stacks the open panes one above the other"
            (and views-box arrange-box (not= (:y views-box) (:y arrange-box))) {:views views-box :arrange arrange-box})
    (check! "Reset to default puts the arrangement and spacing back" (and (= :folders reset) (= spread-before spread-reset))
            [reset spread-reset])))

(defn- arranging-by-changes
  "The demo's core and harvest have two changes each, core's taking more
  lines, and util one."
  [chromium]
  (p/let [page (harness/open! chromium {:data "orchard" :sky "night" :changes "demo"})
          _ (harness/still! page)
          _ (press! page "a")
          _ (harness/state-becomes! page [:open-panes :arrange] some?)
          _ (dom/click-text! page ".hud-arrange .option" "Most changes")
          arranged (harness/state-becomes! page [:arrangement] #(= :changes %))
          visible-ids (harness/state-at page [:visible-ids])
          changed ["orchard.core" "orchard.harvest" "orchard.util"]
          before? (fn [[[earlier-x earlier-y _ earlier-height] [later-x later-y _ later-height]]]
                    (or (< earlier-x later-x) (< (- earlier-y earlier-height) (- later-y later-height))))
          in-order? (fn [places]
                      (and (every? some? places)
                           (every? before? (partition 2 1 (take 3 places)))
                           (every? #(before? [(nth places 2) %]) (drop 3 places))))
          ;; The pages set off for the wall a frame after the arrangement changes.
          ordered (wait/until #(p/let [places (p/all (mapv (fn [id] (harness/screen-of page id))
                                                           (into changed (remove (set changed)) visible-ids)))]
                                 (in-order? places))
                              harness/glide-patience)
          _ (harness/dispatch! page [:visit-namespace "orchard.core"])
          ranking (wait/until #(dom/text page ".hud-inspector .inspector-rank") 5000)]
    (check! "Most changes places the pages" (= :changes arranged) arranged)
    (check! "the page with the most changes comes first, then the next, and unchanged pages last"
            ordered)
    (check! "the inspector counts its changes"
            (= (str "#1 of " (count visible-ids) " in Most changes, with 2 changes") ranking) ranking)
    (check! "the page of changes threw no errors" (empty? (harness/errors page)) (harness/errors page))
    (harness/close! page)))

(defn- dock [page]
  (p/let [_ (.click (.first (.locator page ".hud-arrange .pane-minimize")))
          minimized (harness/state-becomes! page [:dock :minimized] #(seq %))
          _ (.click (.first (.locator page ".hud-arrange .pane-minimize")))
          _ (harness/state-becomes! page [:dock :minimized] empty?)]
    (check! "a pane minimizes to its header" (seq minimized) minimized)))

(defn- inspector [page]
  (p/let [_ (press! page "Escape")
          _ (press! page "Escape")
          _ (harness/dispatch! page [:visit-namespace "orchard.harvest"])
          shown (wait/until #(dom/has-class? page ".hud-inspector" "is-open") 5000)
          _ (dom/click! page ".hud-inspector .minimize-button")
          minimized (harness/state-becomes! page [:inspector-minimized?] true?)
          _ (dom/click! page ".hud-inspector .minimize-button")
          _ (harness/state-becomes! page [:inspector-minimized?] false?)
          _ (press! page "i")
          hidden (harness/state-becomes! page [:inspector-hidden?] true?)
          gone (wait/until #(p/let [open (dom/has-class? page ".hud-inspector" "is-open")] (not open)) 3000)
          _ (press! page "i")
          back (harness/state-becomes! page [:inspector-hidden?] false?)]
    (check! "the inspector opens on a page visited" shown)
    (check! "its minimize button shrinks it to its header" (true? minimized))
    (check! "I hides the inspector entirely" (and (true? hidden) gone))
    (check! "and I brings it back" (false? back))))

(defn- legend [page]
  (p/let [_ (press! page "?")
          opened (harness/state-becomes! page [:legend-open?] true?)
          shown (wait/until #(dom/visible? page ".hud-legend") 3000)
          _ (press! page "?")
          closed (harness/state-becomes! page [:legend-open?] false?)]
    (check! "? opens the legend" (and (true? opened) shown))
    (check! "and closes it" (false? closed))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (toolbar-buttons page)
           (views-tree page)
           (going-to page)
           (flying-after-everything page)
           (switches page)
           (flipping page)
           (searching-over-a-pane page)
           (closing-sections page)
           (toggling-by-key page "v" :views)
           (toggling-by-key page "a" :arrange)
           (toggling-by-key page "c" :coworkers)
           (toggling-by-key page "t" :tours)
           (hiding-bars page)
           (arranging page)
           (dock page)
           (inspector page)
           (legend page)
           (toolbar-keys page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (arranging-by-changes chromium)))))
