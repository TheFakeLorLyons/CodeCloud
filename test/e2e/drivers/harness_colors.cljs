(ns harness-colors
  "Text contrast of the HUD in a light theme by day and a dark one by night."
  (:require [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private least-contrast
  "WCAG's minimum for large text, which the HUD's labels are."
  3)

(defn- text-luminance [page selector]
  (dom/evaluate page "(selector) => {
      const element = document.querySelector(selector);
      const [red, green, blue] = getComputedStyle(element).color.match(/[\\d.]+/g).map(Number);
      const channel = value => { const c = value / 255; return c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4); };
      return 0.2126 * channel(red) + 0.7152 * channel(green) + 0.0722 * channel(blue);
    }" selector))

(defn- readable! [page theme label region-selector text-selector]
  (p/let [shown (wait/until #(dom/visible? page region-selector) 20000)
          box (when shown (dom/box page region-selector))
          region (when box (pixels/stats page (select-keys box [:x :y :width :height])))
          text (when box (text-luminance page text-selector))
          ratio (when (and region text) (pixels/contrast text (:luminance region)))]
    (check! (str label " stands out in the " theme " theme") (and ratio (>= ratio least-contrast))
            {:shown (boolean shown) :contrast ratio :text text :region (:luminance region)})))

(defn- with-pane!
  "Opens a pane through its event, the surest way, measures it, and
  closes it."
  [page event state-path measure!]
  (let [patience 20000]
    (p/let [_ (harness/dispatch! page [event])
            _ (harness/state-becomes! page state-path true? patience)
            _ (measure!)
            _ (harness/dispatch! page [event])]
      (harness/state-becomes! page state-path not patience))))

(defn- pass [chromium theme sky]
  (p/let [page (harness/open! chromium {:data "orchard" :theme theme :sky sky})
          _ (harness/still! page)
          _ (readable! page theme "the cloud's name" ".hud-title" ".hud-title")
          _ (harness/dispatch! page [:visit-namespace "orchard.harvest"])
          _ (readable! page theme "the inspector" ".hud-inspector" ".hud-inspector .inspector-header")
          _ (harness/dispatch! page [:escape])
          _ (with-pane! page :toggle-views-panel [:views-open?]
              #(readable! page theme "the Views pane" ".hud-views .panel-header" ".hud-views .panel-header"))
          _ (with-pane! page :toggle-coworkers [:presence :pane-open?]
              #(readable! page theme "the Coworkers pane" ".hud-coworkers .panel-header" ".hud-coworkers .panel-header"))
          _ (with-pane! page :toggle-repl [:repl :open?]
              #(readable! page theme "the REPL pane" ".hud-repl .repl-header" ".hud-repl .repl-tab-label"))
          _ (harness/deliver! page {:type :host/notice :message "A notice to read in this theme."})
          _ (readable! page theme "a notice" ".hud-notices .notice" ".hud-notices .notice span")
          _ (harness/dispatch! page [:dismiss-notice 0])
          _ (harness/dispatch! page [:open-menu {:kind :page :id "orchard.harvest" :x 500 :y 300}])
          _ (readable! page theme "a page's menu" ".hud-menu.is-open" ".hud-menu.is-open .menu-item")]
    (check! (str "the " theme " page threw no errors") (empty? (harness/errors page)) (harness/errors page))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)]
     (p/do (pass chromium "light" "day")
           (pass chromium "dark" "night")))))
