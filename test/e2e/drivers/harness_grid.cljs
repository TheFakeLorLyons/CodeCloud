(ns harness-grid
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- cells [page]
  (harness/state-at page [:grid :cells]))

(defn- tab-ids [cell]
  (mapv :id (:tabs cell)))

(defn- empty-grid [page]
  (p/let [_ (.press (.-keyboard page) "g")
          notices (wait/until #(p/let [found (dom/texts page ".hud-notices .notice span")]
                                 (when (some (fn [notice] (string/includes? notice "Pin a page")) found) found))
                              5000)]
    (check! "G with nothing pinned says how to pin" (some? notices))
    (harness/dispatch! page [:dismiss-notice 0])))

(defn- from-the-menu [page]
  (p/let [_ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.util" :x 400 :y 300}])
          items (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")] (when (seq found) found)) 5000)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Pin to the grid")
          shown (harness/state-becomes! page [:grid :shown?] true?)
          drawn (wait/until #(p/let [found (dom/count-of page ".hud-grid .grid-cell")] (= 1 found)) 5000)
          label (dom/text page ".hud-grid .grid-tab-label")]
    (check! "a page's menu offers to pin it" (some #(string/includes? % "Pin to the grid") items) items)
    (check! "pinning shows the grid with the page in a cell" (and shown drawn) {:shown shown :drawn drawn})
    (check! "the cell's tab names the page" (string/includes? (str label) "util") label)))

(defn- filling [page]
  (p/let [_ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.trees" :x 400 :y 300}])
          beside (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")]
                                (some (fn [item] (when (string/includes? item "Pin as a tab beside") item)) found))
                             5000)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Pin as a tab beside")
          joined (wait/until #(p/let [found (cells page)] (when (= ["orchard.util" "orchard.trees"] (tab-ids (first found))) found)) 5000)
          _ (harness/dispatch! page [:pin {:kind :page :id "orchard.harvest"}])
          _ (harness/dispatch! page [:pin {:kind :page :id "orchard.fruit"}])
          _ (harness/dispatch! page [:pin {:kind :page :id "orchard.soil"}])
          four (wait/until #(p/let [found (dom/count-of page ".hud-grid .grid-cell")] (when (= 4 found) found)) 5000)
          _ (harness/dispatch! page [:focus-grid-cell 1])
          _ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.bees" :x 400 :y 300}])
          _ (wait/until #(p/let [found (dom/texts page ".hud-menu.is-open .menu-item")] (seq found)) 5000)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Pin to the grid")
          full-joined (wait/until #(p/let [found (cells page)] (when (= ["orchard.harvest" "orchard.bees"] (tab-ids (get found 1))) found)) 5000)]
    (check! "while the grid has room, a page's menu offers a tab beside the cell clicked last"
            (string/includes? (str beside) "util") beside)
    (check! "the page joins that cell as a tab" (some? joined))
    (check! "the grid holds four cells" (= 4 four) four)
    (check! "once the grid is full, Pin to the grid joins the cell clicked last" (some? full-joined))))

(defn- tabs [page]
  (p/let [cell (.nth (.locator page ".hud-grid .grid-cell") 1)
          _ (.click (.first (.locator cell ".grid-tab-select")))
          shown (wait/until #(p/let [found (cells page)] (when (zero? (:active (get found 1))) found)) 5000)
          _ (.click (.last (.locator cell ".grid-tab-close")))
          closed (wait/until #(p/let [found (cells page)] (when (= ["orchard.harvest"] (tab-ids (get found 1))) found)) 5000)]
    (check! "a click on a tab shows it" (some? shown))
    (check! "a tab's × takes the page out of the grid" (some? closed))))

(defn- first-zoom-becomes!
  "The first cell's zoom once it passes `wanted?`, or nil."
  [page wanted?]
  (wait/until #(p/let [found (cells page)]
                 (let [zoom (:zoom (first found))]
                   (when (wanted? zoom) zoom)))
              5000))

(defn- zooming [page]
  (p/let [cell (.first (.locator page ".hud-grid .grid-cell"))
          control (.locator cell ".zoom-control")
          typed-box (.locator control ".zoom-input")
          slider (.locator control ".zoom-slider")
          _ (.click (.locator control ".zoom-in"))
          zoomed (first-zoom-becomes! page #(> % 1))
          shown (wait/until #(p/let [value (.inputValue typed-box)] (when (not= "100" value) value)) 3000)
          _ (.fill typed-box "150")
          _ (.press typed-box "Enter")
          typed (first-zoom-becomes! page #(= 1.5 %))
          _ (.fill typed-box "900")
          _ (.press typed-box "Enter")
          bounded (first-zoom-becomes! page #(= 3 %))
          bounded-shown (.inputValue typed-box)
          _ (.fill slider "200")
          slid (first-zoom-becomes! page #(= 2 %))
          _ (.dblclick slider)
          reset (first-zoom-becomes! page #(= 1 %))
          _ (harness/dispatch! page [:set-cell-zoom 0 1])
          _ (first-zoom-becomes! page #(= 1 %))
          _ (harness/dispatch! page [:focus-grid-cell 1])
          order-before (p/let [found (cells page)] (mapv tab-ids found))
          slider-box (.boundingBox slider)
          track-y (+ (.-y slider-box) (/ (.-height slider-box) 2))
          _ (.move (.-mouse page) (+ (.-x slider-box) (* 0.2 (.-width slider-box))) track-y)
          _ (.down (.-mouse page))
          _ (.move (.-mouse page) (+ (.-x slider-box) (* 0.8 (.-width slider-box))) track-y #js {:steps 8})
          _ (.up (.-mouse page))
          dragged (first-zoom-becomes! page #(> % 1.5))
          order-after (p/let [found (cells page)] (mapv tab-ids found))
          _ (harness/dispatch! page [:set-cell-zoom 0 1])
          _ (first-zoom-becomes! page #(= 1 %))
          body (dom/box page ".hud-grid .grid-cell .grid-cell-body")
          [x y] (dom/center body)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          _ (.wheel (.-mouse page) 0 -240)
          _ (.up (.-keyboard page) "Control")
          wheeled (first-zoom-becomes! page #(> % 1))
          others (cells page)]
    (check! "a cell's + zooms that cell" (some? zoomed) zoomed)
    (check! "the box beside its slider shows the zoom in percent" (some? shown) shown)
    (check! "a percent typed in the box sets the zoom" (some? typed) typed)
    (check! "a percent past the most stops at the most" (and (some? bounded) (= "300" bounded-shown)) [bounded bounded-shown])
    (check! "the slider sets the zoom" (some? slid) slid)
    (check! "a double-click on the slider sets the editor's size again" (some? reset) reset)
    (check! "dragging the slider of a cell not focused zooms it" (some? dragged) dragged)
    (check! "and leaves the cells where they stand" (= order-before order-after) [order-before order-after])
    (check! "Ctrl+wheel over a cell zooms it" (some? wheeled) wheeled)
    (check! "and no other cell" (every? #(= 1 (:zoom %)) (rest others)) (map :zoom others))
    (.dblclick slider)))

(def ^:private harvest-path "src/orchard/harvest.clj")

(defn- previewed
  "{:preview-zoom :pixels} of the preview the inspect key opens over
  `round-to` on line 4 of the harvest page, its zoom and the font size of
  its code, once the key is let go and the preview closes."
  [page]
  (p/let [[x y] (harness/point-of page "orchard.harvest" harvest-path 4 10)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          pixels (wait/until #(p/let [names (dom/texts page ".hud-preview .preview-name")]
                                (when (some (fn [entry] (string/includes? entry "round-to")) names)
                                  (dom/evaluate page "() => parseFloat(getComputedStyle(document.querySelector('.hud-preview .preview-code')).fontSize)")))
                             5000)
          preview-zoom (harness/state-at page [:preview :stack 0 :zoom])
          _ (.up (.-keyboard page) "Control")
          _ (wait/until #(p/let [found (harness/state-at page [:preview :stack])] (empty? found)) 5000)]
    {:preview-zoom preview-zoom :pixels pixels}))

(defn- previewing
  "The harvest page, alone in cell 1 since its other tab closed, previews
  `round-to` at the cell's zoom."
  [page]
  (p/let [usual (previewed page)
          _ (harness/dispatch! page [:set-cell-zoom 1 1.5])
          _ (wait/until #(p/let [found (cells page)] (= 1.5 (:zoom (get found 1)))) 5000)
          _ (wait/pause 300)
          zoomed (previewed page)
          _ (harness/dispatch! page [:set-cell-zoom 1 1])]
    (check! "a preview opened in a cell takes the cell's zoom" (= 1.5 (:preview-zoom zoomed)) zoomed)
    (check! "and draws its code that much larger than at the editor's size"
            (and (:pixels usual) (:pixels zoomed)
                 (< (js/Math.abs (- (/ (:pixels zoomed) (:pixels usual)) 1.5)) 0.02))
            [usual zoomed])))

(defn- border [page]
  (p/let [before (harness/state-at page [:grid :splits :column])
          handle (dom/box page ".hud-grid .grid-border")
          [x y] (dom/center handle)
          _ (.move (.-mouse page) x y)
          _ (.down (.-mouse page))
          _ (.move (.-mouse page) (- x 120) y #js {:steps 6})
          _ (.up (.-mouse page))
          after (harness/state-becomes! page [:grid :splits :column] #(not= before %))]
    (check! "dragging the border between the columns resizes them" (not= before after) [before after])))

(defn- toggling [page]
  (p/let [_ (dom/evaluate page "() => document.activeElement && document.activeElement.blur()")
          _ (.press (.-keyboard page) "g")
          hidden (harness/state-becomes! page [:grid :shown?] false?)
          _ (.press (.-keyboard page) "g")
          shown (harness/state-becomes! page [:grid :shown?] true?)
          kept (cells page)]
    (check! "G hides the grid" (false? hidden))
    (check! "and shows it again as it was" (and (true? shown) (= 4 (count kept))) (count kept))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (empty-grid page)
           (from-the-menu page)
           (filling page)
           (tabs page)
           (zooming page)
           (previewing page)
           (border page)
           (toggling page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
