(ns harness-panes
  "The side panes, the dock, the inspector, and the legend."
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

(defn- views-tree [page]
  (p/let [_ (dom/click! page ".views-button")
          opened (harness/state-becomes! page [:views-open?] true?)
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
    (check! "the Views button opens the Views pane" (true? opened))
    (check! "the pane lists the cloud's folders" (some? folders) folders)
    (check! "a folder opens to list its pages" (some? pages-shown) pages-shown)
    (check! "unchecking a folder hides its pages from the cloud" (= (dec (count before)) (count fewer)) [(count before) (count fewer)])
    (check! "the title shows that a filter is on" chip)
    (check! "a filter saves as a view under the name typed" (and offered (some? saved)))
    (check! "Everything shows every page again" (= (count before) (count all-back)))))

(defn- menu-items-of
  "The items of the menu a right-click on `row` opens."
  [page row]
  (p/let [_ (.click row #js {:button "right"})]
    (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")] (when (seq found) found)) 5000)))

(defn- flown-to!
  "[x y half-width half-height] of page `namespace-id` once a flight that
  just began ends."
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
  "Everything asks for the whole cloud to be framed a moment later, which
  a flight asked for in that moment keeps from happening."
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
    (check! "Color the toolbar's icons switches their colors" (not= colors-before colors-after) [colors-before colors-after])
    (check! "Preview definitions turns previews off" (false? previews-off))
    (check! "the Views pane keeps no zoom of its own" (zero? zoom-controls) zoom-controls)))

(defn- hiding-bars [page]
  (p/let [_ (press! page "t")
          hiding (harness/state-becomes! page [:auto-hide-bars?] true?)
          marked (wait/until #(dom/has-class? page ".hud" "is-auto-hiding") 3000)
          _ (press! page "t")
          shown (harness/state-becomes! page [:auto-hide-bars?] false?)]
    (check! "T auto-hides the toolbars" (and (true? hiding) marked))
    (check! "T again keeps them" (false? shown))))

(defn- arranging [page]
  (p/let [_ (press! page "a")
          opened (harness/state-becomes! page [:arrange-open?] true?)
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
    (check! "A opens the Arrange pane" (true? opened))
    (check! "an arrangement places the pages by its measure" (= :references arranged) arranged)
    (check! "] spreads the pages" (> wider spread-before) [spread-before wider])
    (check! "a color layer's switch changes the layers" (not= layers-before layers-after))
    (check! "the dock stacks the open panes one above the other"
            (and views-box arrange-box (not= (:y views-box) (:y arrange-box))) {:views views-box :arrange arrange-box})
    (check! "Reset to default puts the arrangement and spacing back" (and (= :folders reset) (= spread-before spread-reset))
            [reset spread-reset])))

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
     (p/do (views-tree page)
           (going-to page)
           (flying-after-everything page)
           (switches page)
           (hiding-bars page)
           (arranging page)
           (dock page)
           (inspector page)
           (legend page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
