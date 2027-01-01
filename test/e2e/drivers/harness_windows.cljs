(ns harness-windows
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.static-server :as static-server]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- window-of [page kind]
  (p/let [found (harness/state-at page [:windows])]
    (some #(when (= kind (:kind %)) %) found)))

(defn- menu [page]
  (p/let [_ (dom/click! page ".windows-button")
          opened (harness/state-becomes! page [:windows-menu-open?] true?)
          items (dom/texts page ".windows-menu .windows-menu-item")
          headings (dom/texts page ".windows-menu .windows-address-form label")
          address (dom/present? page ".windows-menu .windows-address-form input")
          _ (dom/click-text! page ".windows-menu .windows-menu-item" "Show a file from this folder")
          markdown (wait/until #(window-of page :markdown) 5000)
          rendered (wait/until #(p/let [found (dom/texts page ".cloud-window .window-markdown h1")]
                                  (some (fn [heading] (when (string/includes? heading "Orchard notes") heading)) found))
                               10000)
          bold (dom/count-of page ".cloud-window .window-markdown strong")
          title (dom/texts page ".cloud-window .window-title")]
    (check! "the windows button opens the windows menu" (true? opened))
    (check! "the menu offers a web page by its address and a file from the folder"
            (and address (some #(string/includes? % "Show a web page") headings) (some #(string/includes? % "Show a file") items))
            {:items items :headings headings})
    (check! "a Markdown file opens in a window" (some? markdown) markdown)
    (check! "the window renders the Markdown" (and (some? rendered) (pos? bold)) {:heading rendered :bold bold})
    (check! "the window's bar names the file" (some #(string/includes? % "guide.md") title) title)))

(defn- flight-kept
  "A refit that came due once pulled the camera back from a flight."
  [page]
  (p/let [{window-id :id} (window-of page :markdown)
          body-selector (str ".cloud-window[data-window=\"" window-id "\"] .window-body")
          _ (harness/dispatch! page [:frame-all])
          _ (harness/still! page)
          among-all (dom/box page body-selector)
          _ (harness/dispatch! page [:set-header-mode :alone])
          _ (harness/dispatch! page [:fly-to-window window-id])
          ;; A refit comes due 700 ms after it is asked for.
          _ (wait/pause 1500)
          _ (harness/still! page)
          flown (dom/box page body-selector)
          _ (harness/dispatch! page [:set-header-mode :beside])
          _ (wait/pause 1500)
          _ (harness/still! page)]
    (check! "a flight to a window keeps the camera when a refit asked for before it comes due"
            (> (:width flown) (* 2 (:width among-all)))
            {:among-all (:width among-all) :flown (:width flown)})))

(defn- pdf [page]
  (p/let [_ (harness/deliver! page {:type :host/open-window :kind :pdf :source "harvest.pdf"})
          opened (wait/until #(window-of page :pdf) 5000)
          drawn (wait/until #(p/let [found (dom/evaluate page "() => [...document.querySelectorAll('.cloud-window canvas')].filter(c => c.width > 0 && c.height > 0).length")]
                               (pos? found))
                            15000)]
    (check! "a PDF opens in a window" (some? opened) opened)
    (check! "pdf.js draws its pages" drawn)))

(defn- html [page]
  (p/let [_ (harness/deliver! page {:type :host/open-window :kind :html :source "page.html"})
          opened (wait/until #(window-of page :html) 5000)
          framed (wait/until #(p/let [frames (vec (.frames page))]
                                (some (fn [frame] (when (string/includes? (.url frame) "page.html") frame)) frames))
                             10000)
          scripted (when framed
                     (wait/until #(p/let [found (dom/evaluate framed "() => document.body ? document.body.innerText : ''")]
                                    (when (seq found) found))
                                 5000))]
    (check! "an HTML file opens in a window" (some? opened) opened)
    (check! "the window loads the page beside its files" (some? scripted) scripted)))

(defn- port-alone [page]
  (p/let [_ (harness/dispatch! page [:toggle-windows-menu])
          _ (harness/state-becomes! page [:windows-menu-open?] true?)
          _ (.fill (.locator page ".windows-menu .windows-address-form input") "1971/status")
          _ (.press (.locator page ".windows-menu .windows-address-form input") "Enter")
          web (wait/until #(window-of page :web) 5000)]
    (check! "a port alone stands for a page on localhost" (= "http://localhost:1971/status" (:source web)) (:source web))))

(defn- held-page
  "The wheel and a drag reach the page of a held window, laid out at the
  size it shows."
  [page]
  (p/let [port (process/free-port)
          {:keys [server]} (static-server/start! (path/join (job/root) "test-resources" "windows") port)
          _ (check/on-finish! #(.close server))
          _ (harness/dispatch! page [:toggle-windows-menu])
          _ (harness/state-becomes! page [:windows-menu-open?] true?)
          _ (.fill (.locator page ".windows-menu .windows-address-form input") (str port "/long.html"))
          _ (.press (.locator page ".windows-menu .windows-address-form input") "Enter")
          {window-id :id} (wait/until #(p/let [found (harness/state-at page [:windows])]
                                         (some (fn [window] (when (string/includes? (str (:source window)) "long.html") window)) found))
                                      5000)
          frame (wait/until #(some (fn [frame] (when (string/includes? (.url frame) "/long.html") frame)) (vec (.frames page))) 10000)
          _ (wait/until #(p/let [rows (dom/evaluate frame "() => document.querySelectorAll('p').length")] (pos? rows)) 10000)
          _ (harness/dispatch! page [:fly-to-window window-id])
          _ (harness/still! page)
          window-selector (str ".cloud-window[data-window=\"" window-id "\"]")
          body (dom/box page (str window-selector " .window-body"))
          [x y] (dom/center body)
          _ (.click (.-mouse page) x y)
          held (wait/until #(dom/has-class? page window-selector "is-active") 2000)
          laid-out (dom/laid-out-width frame (:width body))
          in-cloud (dom/scroll-and-select! page frame body)
          _ (harness/dispatch! page [:pin {:kind :window :id window-id}])
          cell (wait/until #(dom/box page ".hud-grid .grid-cell .grid-cell-body") 5000)
          [cell-x cell-y] (dom/center cell)
          ;; A pointer moving over a cell's window hands it the pointer.
          _ (.move (.-mouse page) 4 cell-y)
          _ (.move (.-mouse page) cell-x cell-y #js {:steps 4})
          in-cell (dom/scroll-and-select! page frame cell)
          _ (harness/dispatch! page [:unpin {:kind :window :id window-id}])
          _ (harness/dispatch! page [:close-window window-id])]
    (check! "a click on a page's window hands it the pointer" held)
    (check! "a held window lays its page out at the size it shows" (< (js/Math.abs (- laid-out (:width body))) 2)
            {:laid-out laid-out :shown (:width body)})
    (check! "the wheel scrolls a page from another site in its window" (some? (:scrolled in-cloud)) in-cloud)
    (check! "a drag selects the page's text" (seq (:selected in-cloud)) in-cloud)
    (check! "the wheel and a drag reach the page in a grid cell too" (and (:scrolled in-cell) (seq (:selected in-cell))) in-cell)))

(defn- hiding [page]
  (p/let [{markdown-id :id} (window-of page :markdown)
          _ (dom/click! page ".views-button")
          listed (wait/until #(p/let [found (dom/texts page ".hud-views .window-list .visibility-name")] (when (seq found) found)) 5000)
          _ (.uncheck (.first (.locator page ".hud-views .window-list .visibility-toggle")))
          hidden (wait/until #(p/let [found (harness/state-at page [:windows])]
                                (some (fn [window] (when (and (= markdown-id (:id window)) (:hidden? window)) window)) found))
                             5000)
          _ (.check (.first (.locator page ".hud-views .window-list .visibility-toggle")))
          _ (dom/click! page ".views-button")]
    (check! "the Views pane lists the open windows" (some #(string/includes? % "guide.md") listed) listed)
    (check! "unchecking a window hides it from the cloud while it stays open" (some? hidden))))

(defn- pinning [page]
  (p/let [{markdown-id :id} (window-of page :markdown)
          _ (harness/dispatch! page [:pin {:kind :window :id markdown-id}])
          pinned (harness/state-becomes! page [:grid :cells] #(some (fn [cell] (some (fn [tab] (= markdown-id (:id tab))) (:tabs cell))) %))
          shown (wait/until #(p/let [cell (dom/box page ".hud-grid .grid-cell .grid-cell-body")
                                     window (dom/box page ".cloud-window:has(.window-markdown)")]
                                (and cell window
                                     (<= (- (:x cell) 2) (:x window)) (<= (- (:y cell) 2) (:y window))
                                     (<= (+ (:x window) (:width window)) (+ (:x cell) (:width cell) 2))))
                            5000)]
    (check! "a window pins to the grid" (some? pinned))
    (check! "the window shows inside the cell" shown)
    (harness/dispatch! page [:unpin {:kind :window :id markdown-id}])))

(defn- closing [page]
  (p/let [before (harness/state-at page [:windows])
          {web-id :id} (window-of page :web)
          _ (harness/dispatch! page [:close-window web-id])
          after (harness/state-becomes! page [:windows] #(< (count %) (count before)))]
    (check! "closing a window takes it away" (= (dec (count before)) (count after)))))

(def ^:private open-before-the-pages
  "Once the cloud has heard from its host, and before its first pages."
  "(() => {
     const timer = setInterval(() => {
       if (!window.codecloudStateAt || window.codecloudStateAt('[:cloud-name]') === 'nil') return;
       clearInterval(timer);
       window.openedBefore = window.codecloudStateAt('[:snapshot :id]') === 'nil';
       window.codecloudDispatch('[:open-window {:kind :html :source \"page.html\"}]');
     }, 5);
   })()")

(defn- opened-early
  "The flight once went to where the window stood beside an empty cloud."
  [chromium]
  (p/let [page (harness/open! chromium {:data "orchard" :sky "night"} {:script open-before-the-pages})
          _ (harness/still! page)
          before? (dom/evaluate page "() => window.openedBefore")
          {:keys [x y width height] :as shown} (dom/box page ".cloud-window")
          middle (when shown [(+ x (/ width 2)) (+ y (/ height 2))])]
    (check! "a window opened before the pages come is flown to once they have"
            (and before? middle (harness/near-center? middle)) {:before? before? :middle middle})
    (harness/close! page)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           _ (opened-early chromium)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (menu page)
           (flight-kept page)
           (pdf page)
           (html page)
           (port-alone page)
           (held-page page)
           (hiding page)
           (pinning page)
           (closing page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
