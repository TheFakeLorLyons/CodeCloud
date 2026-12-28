(ns codecloud.e2e.harness
  "Drives the browser harness, dev/index.html, through the hooks
  codecloud.harness.hooks sets."
  (:require ["path" :as path]
            [clojure.edn :as edn]
            [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.static-server :as static-server]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defonce ^:private served-url (atom nil))

(defonce ^:private page-errors (atom {}))

(defn- harness-url []
  (or @served-url
      (p/let [{:keys [server port]} (static-server/start! (job/root))]
        (check/on-finish! #(.close server))
        (reset! served-url (str "http://127.0.0.1:" port "/dev/index.html")))))

(defn- query-string [options]
  (string/join "&" (map (fn [[option-key option-value]]
                          (str (name option-key) "=" (js/encodeURIComponent (str option-value))))
                        options)))

(defn- read-value
  "Unknown tags read as their forms."
  [printed]
  (try
    (edn/read-string {:default (fn [_tag form] form)} printed)
    (catch :default _ printed)))

(defn state-at [page state-path]
  (p/let [printed (dom/evaluate page "statePath => window.codecloudStateAt(statePath)" (pr-str state-path))]
    (read-value printed)))

(defn drawing
  "[draw-calls triangles objects changed?] of the last frame."
  [page]
  (p/let [found (dom/evaluate page "() => window.codecloudDrawing()")]
    (js->clj found)))

(defn highlighted
  "[sources times]."
  [page]
  (p/let [found (dom/evaluate page "() => window.codecloudHighlighted()")]
    (js->clj found)))

(defn minimaps [page]
  (p/let [found (dom/evaluate page "() => window.codecloudMinimaps()")]
    (js->clj found)))

(defn dispatch! [page event]
  (dom/evaluate page "event => window.codecloudDispatch(event)" (pr-str event)))

(defn deliver!
  "As if the host sent it."
  [page message]
  (dom/evaluate page "message => window.codecloudDeliver(message)" (pr-str message)))

(defn sent
  "Types of the view's latest messages."
  [page]
  (p/let [printed (dom/evaluate page "() => window.codecloudSent()")]
    (read-value printed)))

(defn asked
  "Intents, in order."
  [page]
  (p/let [printed (dom/evaluate page "() => window.codecloudAsked()")]
    (read-value printed)))

(defn screen-of
  "[x y half-width half-height], or nil."
  [page namespace-id]
  (p/let [found (dom/evaluate page "id => window.codecloudScreenOf(id)" namespace-id)]
    (some-> found js->clj)))

(defn point-of
  "[x y], or nil."
  [page namespace-id file-path line column]
  (p/let [found (dom/evaluate page "([id, file, line, column]) => window.codecloudPointOf(id, file, line, column)"
                           [namespace-id file-path line column])]
    (some-> found js->clj)))

(defn view-of
  "[x y z distance azimuth] of the cloud's camera, or of that on a slide."
  [page on-slide?]
  (p/let [found (dom/evaluate page "onSlide => window.codecloudView(onSlide)" on-slide?)]
    (js->clj found)))

(defn flying? [page]
  (dom/evaluate page "() => window.codecloudFlying()"))

(defn- settled? [page]
  (dom/evaluate page "() => window.codecloudSettled()"))

(defn lit [page]
  (p/let [printed (dom/evaluate page "() => window.codecloudLit()")]
    (read-value printed)))

(defn find-boxes
  "[shown current]."
  [page]
  (p/let [found (dom/evaluate page "() => window.codecloudFindBoxes()")]
    (js->clj found)))

(defn still!
  "Waits for the layout and any flight."
  ([page] (still! page 20000))
  ([page patience]
   (wait/until #(p/let [layout-settled (settled? page)
                        in-flight (flying? page)]
                  (and layout-settled (not in-flight)))
               patience)))

(defn drawn!
  "Waits until what the page has been told is on screen. In software a frame
  can take longer than any pause in a job."
  [page]
  (dom/evaluate page "() => new Promise(done => requestAnimationFrame(() => requestAnimationFrame(() => requestAnimationFrame(() => done(true)))))"))

(defn state-becomes!
  "Resolves to the last value read."
  ([page state-path wanted?] (state-becomes! page state-path wanted? 10000))
  ([page state-path wanted? patience]
   (p/let [_ (wait/until #(p/let [value (state-at page state-path)] (wanted? value)) patience)]
     (state-at page state-path))))

(defn- ready-to-point-into? [page namespace-id]
  (dom/evaluate page "id => window.codecloudReadyToPointInto(id)" namespace-id))

(defn lift-page!
  "Resolves once a click into its code would edit, which takes a slow
  machine seconds."
  [page namespace-id query]
  (p/let [_ (.press (.-keyboard page) "/")
          _ (state-becomes! page [:search :open?] true?)
          _ (.type (.-keyboard page) query #js {:delay 20})
          _ (wait/until #(p/let [names (.allTextContents (.locator page ".search-option-name"))]
                           (some #{namespace-id} (vec names)))
                        5000)
          _ (.press (.-keyboard page) "Enter")
          _ (still! page)
          ready (wait/until #(ready-to-point-into? page namespace-id) 60000 50)]
    (when-not ready
      (check/check! (str "the search lifts " namespace-id " until its code is readable") false))))

(defn errors [page]
  (get @page-errors page []))

(defn open!
  "Resolves once the snapshot arrived. `options` are the query string."
  [chromium options]
  (p/let [url (harness-url)
          page (.newPage chromium (clj->js {:viewport {:width 1280 :height 800}
                                            :deviceScaleFactor (job/scale)}))]
    (.addInitScript page #js {:path (path/join (job/root) "test" "e2e" "drawing_watch.js")})
    (.on page "pageerror" (fn [error] (swap! page-errors update page (fnil conj []) (.-message error))))
    (browser/screenshot-on-failure! page "harness")
    (p/do (.goto page (str url "?" (query-string options)))
          (.waitForSelector page ".sky-button" #js {:timeout 60000})
          (wait/until #(p/let [snapshot-id (state-at page [:snapshot :id])] (= :working-tree snapshot-id)) 30000)
          page)))

(defn close!
  "Stays open when a check failed, for the screenshot."
  [page]
  (when-not (check/failed?)
    (.close page)))

(defn click-holding!
  "`held` is such as [\"Control\"]."
  [page [x y] held]
  (let [^js keyboard (.-keyboard page)]
    (p/let [_ (reduce (fn [pressed held-key] (p/then pressed #(.down keyboard held-key))) (p/resolved nil) held)
            _ (.click (.-mouse page) x y)]
      (reduce (fn [released held-key] (p/then released #(.up keyboard held-key))) (p/resolved nil) (reverse held)))))

(defn near-center?
  [[x y]]
  (< (js/Math.hypot (- x 640) (- y 400)) 260))
