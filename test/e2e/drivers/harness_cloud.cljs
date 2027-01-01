(ns harness-cloud
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def viewport-center [640 400])

(defn- distance-from-center [[x y]]
  (let [[center-x center-y] viewport-center]
    (js/Math.hypot (- x center-x) (- y center-y))))

(defn- on-screen? [[x y half-width half-height]]
  (and x (< (- half-width) x (+ 1280 half-width)) (< (- half-height) y (+ 800 half-height))))

(defn- arrival [page]
  (p/let [ids (harness/state-at page [:visible-ids])
          title (dom/text page ".hud-title")
          screens (p/all (map #(harness/screen-of page %) ids))]
    (check! "the working tree arrives with every page of the bundle" (= 17 (count ids)) (count ids))
    (check! "the title names the cloud" (string/includes? (str title) "orchard") title)
    (check! "every page draws on screen once the layout settles" (every? on-screen? screens)
            (remove (comp on-screen? second) (map vector ids screens)))))

(defn- finding [page]
  (p/let [before (harness/screen-of page "orchard.harvest")
          _ (.press (.-keyboard page) "/")
          opened (harness/state-becomes! page [:search :open?] true?)
          focused (dom/focused? page "search-input")
          _ (.type (.-keyboard page) "harvest" #js {:delay 20})
          options (wait/until #(p/let [names (dom/texts page ".search-option-name")]
                                 (when (some #{"orchard.harvest"} names) names))
                              5000)
          _ (.press (.-keyboard page) "Enter")
          _ (harness/still! page)
          after (harness/screen-of page "orchard.harvest")]
    (check! "/ opens the search with the keys in its box" (and opened focused) {:opened opened :focused focused})
    (check! "typing lists the matching pages" (some? options))
    (check! "Enter brings the page found nearer the middle, and larger"
            (and after (< (distance-from-center after) 120) (> (nth after 2) (nth before 2)))
            {:before before :after after})
    (p/let [still-open (harness/state-at page [:search :open?])]
      (check! "the search closes once it flies" (not still-open)))))

(defn- inspecting [page]
  (p/let [[x y] (harness/screen-of page "orchard.harvest")
          _ (.click (.-mouse page) x y)
          focused-id (harness/state-becomes! page [:focused-id] #(= "orchard.harvest" %))
          shown (wait/until #(dom/has-class? page ".hud-inspector" "is-open") 5000)
          header (dom/text page ".hud-inspector .inspector-header")
          definitions (dom/texts page ".hud-inspector .definition-name")]
    (check! "a click on a page focuses it" (= "orchard.harvest" focused-id) focused-id)
    (check! "the inspector opens on the page clicked" (and shown (string/includes? (str header) "harvest")) header)
    (check! "the inspector lists the page's definitions" (some #{"basket"} definitions) definitions)
    (p/do (.press (.-keyboard page) "Escape")
          (p/let [after-escape (harness/state-becomes! page [:focused-id] nil?)]
            (check! "Escape lets the page go" (nil? after-escape) after-escape)))))

(defn- pressing-to-carry [page]
  (p/let [_ (harness/still! page)
          [x y] (harness/screen-of page "orchard.soil")
          _ (harness/click-holding! page [x y] ["Control"])
          _ (harness/drawn! page)
          left (harness/state-at page [:moved-pages])
          [x y half-width] (harness/screen-of page "orchard.soil")
          ^js mouse (.-mouse page)
          _ (.move mouse x y)
          _ (.down (.-keyboard page) "Control")
          _ (.down mouse)
          _ (.move mouse (+ x half-width) y #js {:steps 5})
          _ (.up mouse)
          _ (.up (.-keyboard page) "Control")
          carried (harness/state-becomes! page [:moved-pages] #(contains? % "orchard.soil"))
          _ (harness/dispatch! page [:move-page "orchard.soil" [0 0 0]])]
    (check! "a press with Ctrl that carries a page nowhere leaves it in its folder" (empty? left) left)
    (check! "and a drag with Ctrl carries it" (contains? carried "orchard.soil") carried)))

(defn- framed-whole? [page pressed]
  (p/let [_ (.press (.-keyboard page) pressed)
          _ (wait/pause 300)
          _ (harness/still! page)
          ids (harness/state-at page [:visible-ids])
          screens (p/all (map #(harness/screen-of page %) ids))]
    (every? on-screen? screens)))

(defn- framing [page]
  (p/let [home (framed-whole? page "Home")
          _ (harness/dispatch! page [:double-click-namespace "orchard.harvest"])
          _ (wait/pause 300)
          _ (harness/still! page)
          ids (harness/state-at page [:visible-ids])
          screens (p/all (map #(harness/screen-of page %) ids))
          close-up? (not-every? on-screen? screens)
          other-keys (framed-whole? page "Control+Alt+h")]
    (check! "Home frames the whole cloud again" home)
    (check! "so does Ctrl+Alt+H, for a Home key under Num Lock" (and close-up? other-keys) {:close-up? close-up?})))

(defn- names-display [page]
  (p/let [_ (.press (.-keyboard page) "m")
          names-only (harness/state-becomes! page [:display-mode] #(= :names %))
          _ (.press (.-keyboard page) "m")
          code (harness/state-becomes! page [:display-mode] #(= :code %))]
    (check! "M shows names only" (= :names names-only) names-only)
    (check! "M again shows the code" (= :code code) code)))

(defn- sky [page]
  (p/let [before (harness/state-at page [:sky-mode])
          _ (harness/dispatch! page [:cycle-sky-mode])
          after (harness/state-becomes! page [:sky-mode] #(not= before %))]
    (check! "the sky cycles to another environment" (not= before after) [before after])))

(defn- wrapping
  "The README's third line runs past a page's rows. Resolves to its page."
  [chromium]
  (p/let [readme "README.md"
          page (harness/open! chromium {:data "polyglot" :sky "night" :arrive "README.md:3"})
          point-at (fn [line column] (harness/point-of page readme readme line column))
          _ (wait/until #(harness/screen-of page readme) 10000)
          _ (wait/pause 2500)
          _ (harness/still! page)
          first-line (wait/until #(point-at 0 0) 10000)
          second-line (point-at 1 0)
          long-start (point-at 2 0)
          long-row-end (point-at 2 90)
          long-wrapped (point-at 2 150)
          after-long (point-at 4 0)]
    (let [row-pixels (- (second second-line) (second first-line))]
      (check! "a line longer than a page's rows continues on the row below"
              (and (pos? row-pixels)
                   (> (second long-wrapped) (+ (second long-start) (* 0.5 row-pixels)))
                   (< (first long-wrapped) (first long-row-end)))
              {:row-pixels row-pixels :start long-start :row-end long-row-end :wrapped long-wrapped})
      (check! "the lines below it move down by the rows it takes"
              (> (- (second after-long) (second long-start)) (* 3.5 row-pixels))
              {:row-pixels row-pixels :start long-start :after after-long}))
    page))

(defn- calls-at-rest
  "Draw calls of a frame, once nothing has changed for a while. The last
  steps of a fade can be too small to count as a change."
  [page]
  (let [rest-milliseconds 500
        calls-if-resting #(p/let [[draw-calls _triangles _objects changed?] (harness/drawing page)]
                            (when-not changed? draw-calls))]
    (p/do (harness/drawn! page)
          (wait/until #(p/let [earlier-calls (calls-if-resting)
                               _ (wait/pause rest-milliseconds)
                               later-calls (calls-if-resting)]
                         (when (= earlier-calls later-calls) later-calls))
                      20000))))

(defn- outliving-a-crash
  "With a page near enough to read. Software drawing only acts a crash out:
  a real one also empties the canvases that the text is drawn on."
  [page]
  (p/let [calls-before (calls-at-rest page)
          _ (dom/evaluate page "() => document.querySelector('#codecloud > canvas').getContext('webgl2').getExtension('WEBGL_lose_context').loseContext()")
          told (wait/until #(p/let [notices (dom/text page ".hud-notices")]
                              (when (string/includes? (str notices) "The graphics crashed") notices))
                           5000 50)
          hidden (dom/has-class? page "#codecloud" "is-drawing-lost")
          lost (harness/state-becomes! page [:drawing-lost?] false?)
          calls-after (calls-at-rest page)
          notices (dom/text page ".hud-notices")]
    (check! "a crash of the graphics is told, and its white canvas hidden" (and told hidden) {:told told :hidden hidden})
    (check! "the cloud asks for its drawing back" (false? lost) lost)
    (check! "the pages are drawn again, with their text"
            (and calls-before (= calls-before calls-after))
            [calls-before calls-after])
    (check! "the notice goes" (string/blank? notices) notices)))

(defn- waiting-to-draw
  "As in a cloud opened just after two crashes."
  [chromium]
  (p/let [^js context (.newContext chromium)
          _ (.addInitScript context "
              const getContext = HTMLCanvasElement.prototype.getContext;
              HTMLCanvasElement.prototype.getContext = function (kind, ...rest) {
                if (kind !== 'webgl2' || performance.now() > 2500) return getContext.call(this, kind, ...rest);
                setTimeout(() => { window.told = document.querySelector('.cannot-draw')?.textContent; }, 100);
                return null;
              };")
          page (harness/open! context {:data "orchard" :sky "night"})
          told (dom/evaluate page "() => window.told")
          left-over (dom/evaluate page "() => document.querySelectorAll('.cannot-draw').length")]
    (check! "a cloud that can't draw yet says so" (string/includes? (str told) "opens by itself") told)
    (check! "then it opens" (zero? left-over) left-over)
    (.close context)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (arrival page)
           (finding page)
           (framing page)
           (pressing-to-carry page)
           ;; From afar a click lifts a page; up close it would begin editing.
           (inspecting page)
           (names-display page)
           (sky page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (waiting-to-draw chromium)
           (p/let [polyglot-page (wrapping chromium)]
             (p/do (outliving-a-crash polyglot-page)
                   (check! "the polyglot page threw no errors" (empty? (harness/errors polyglot-page))
                           (harness/errors polyglot-page))))))))
