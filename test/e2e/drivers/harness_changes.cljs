(ns harness-changes
  "A changed page with the last commit's code, held up or kept beside its own."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private changed-page "orchard.util")

(def ^:private changed-path "src/orchard/util.clj")

(def ^:private typed-in-page
  "Another, since a page that was typed in keeps its own text."
  "orchard.harvest")

(def ^:private typed-in-path "src/orchard/harvest.clj")

(defn- aspect
  "Width over height, the same however close the page is."
  [page namespace-id]
  (p/let [[_ _ half-width half-height] (harness/screen-of page namespace-id)]
    (/ half-width half-height)))

(defn- near? [this-aspect that-aspect]
  (< (js/Math.abs (- this-aspect that-aspect)) 0.02))

(defn- aspect-becomes! [page wanted?]
  (p/let [_ (wait/until #(p/let [found (aspect page changed-page)] (wanted? found)) 5000)]
    (aspect page changed-page)))

(defn- point-at! [page namespace-id]
  (p/let [[x y] (harness/screen-of page namespace-id)
          _ (.move (.-mouse page) x (inc y))
          _ (.move (.-mouse page) x y)]
    (harness/state-becomes! page [:hovered-id] #(= namespace-id %))))

(defn- press-toggle! [page]
  (let [^js keyboard (.-keyboard page)]
    (p/do (.down keyboard "Control")
          (.down keyboard "Shift")
          (.press keyboard "d")
          (.up keyboard "Shift")
          (.up keyboard "Control"))))

(defn- marked-lines-become! [page wanted?]
  (p/let [_ (wait/until #(p/let [found (harness/marked-lines page typed-in-page)] (wanted? found)) 10000)]
    (harness/marked-lines page typed-in-page)))

(defn- legend-tells-of-boxes? [page]
  (p/let [rows (dom/texts page ".legend-marks")]
    (string/includes? (string/join rows) "Added lines")))

(defn- type-a-line! [page]
  (p/let [^js keyboard (.-keyboard page)
          [x y] (harness/point-of page typed-in-page typed-in-path 0 2)
          _ (.click (.-mouse page) x y)
          _ (harness/state-becomes! page [:editing :path] #(= typed-in-path %))
          _ (wait/until #(dom/focused? page "edit-input") 5000)
          line-count (p/let [lines (harness/state-at page [:buffers typed-in-path :lines])] (count lines))
          _ (.press keyboard "Home")
          _ (.press keyboard "Enter")
          _ (harness/state-becomes! page [:buffers typed-in-path :lines] #(< line-count (count %)))]
    (harness/drawn! page)))

(defn- take-back-the-line! [page]
  (p/let [^js keyboard (.-keyboard page)
          _ (.press keyboard "Control+z")
          _ (harness/drawn! page)
          _ (.press keyboard "Escape")]
    (harness/state-becomes! page [:editing] nil?)))

(defn- boxes-with-the-layer
  "Starts and ends with the Changes layer on."
  [page]
  (p/let [_ (harness/lift-page! page typed-in-page "harvest")
          _ (harness/dispatch! page [:toggle-legend])
          with-layer (marked-lines-become! page pos?)
          told (wait/until #(legend-tells-of-boxes? page) 5000)
          _ (harness/dispatch! page [:set-color-layers [:folder]])
          with-another (marked-lines-become! page zero?)
          told-with-another (legend-tells-of-boxes? page)
          _ (harness/dispatch! page [:toggle-legend])
          _ (type-a-line! page)
          while-typed-in (harness/marked-lines page typed-in-page)
          _ (harness/dispatch! page [:set-color-layers [:changes]])
          typed-with-layer (marked-lines-become! page #(= (inc with-layer) %))
          _ (take-back-the-line! page)
          again (marked-lines-become! page #(= with-layer %))]
    (check! "with the Changes layer on, changed lines stand on boxes, and the legend tells of them"
            (and (pos? with-layer) told) {:marked with-layer :told told})
    (check! "with another layer they don't, and the legend is silent"
            (and (zero? with-another) (not told-with-another)) {:marked with-another :told told-with-another})
    (check! "nor while the page is typed in" (zero? while-typed-in) while-typed-in)
    (check! "they come back with the layer, one more for a line typed in, until it is taken back"
            (= [(inc with-layer) with-layer] [typed-with-layer again]) [with-layer typed-with-layer again])))

(defn- holding [page]
  (let [^js keyboard (.-keyboard page)]
    (p/let [_ (point-at! page changed-page)
            _ (.down keyboard "Control")
            _ (.down keyboard "Shift")
            held (harness/state-becomes! page [:committed-view :namespace-id] some?)
            _ (.up keyboard "Shift")
            _ (.up keyboard "Control")
            let-go (harness/state-becomes! page [:committed-view] nil?)]
      (check! "holding Ctrl+Shift shows a changed page as committed" (= changed-page held) held)
      (check! "and letting go puts it back" (nil? let-go) let-go))))

(defn- edited-elsewhere!
  "As after an agent's edit, the page's file being at version `content-key`."
  [page content-key line-count]
  (p/let [snapshot-time (harness/state-at page [:snapshot :time])
          node (harness/state-at page [:snapshot :namespaces changed-page])
          ;; A time of its own, so the stand-in host's next difference
          ;; isn't taken from this one.
          _ (harness/deliver! page {:type :host/snapshot-patch :base {:id :working-tree :time snapshot-time}
                                    :parts {:time (inc snapshot-time)} :lost [] :removed []
                                    :changed {changed-page {:parts (select-keys (update-in node [:files 0] assoc
                                                                                           :content-key content-key
                                                                                           :line-count line-count)
                                                                                [:files])
                                                            :lost []}}})]
    (harness/state-becomes! page [:snapshot :namespaces changed-page :files 0 :content-key] #(= content-key %))))

(defn- new-text [page paired]
  (let [line-count 40
        text (string/join "\n" (map #(str "(def seed-" % " " % ")") (range line-count)))]
    (p/let [_ (edited-elsewhere! page "text on its way" line-count)
            waiting (aspect page changed-page)
            ;; The stand-in host knows no such version, and answers with no text.
            asked (harness/state-becomes! page [:sources [changed-page ["text on its way"]]] some?)
            _ (harness/deliver! page {:type :host/sources :snapshot-id :working-tree
                                      :entries [{:source-key [changed-page ["text here"]] :namespace-id changed-page
                                                 :files [{:path changed-path :language :clojure :text text}]}]})
            _ (edited-elsewhere! page "text here" line-count)
            taller (aspect-becomes! page #(< % (* 0.8 paired)))]
      (check! "it stays side by side while new text is on its way" (near? paired waiting) {:paired paired :waiting waiting})
      (check! "which it asks for" (some? asked))
      (check! "and compares the new text once it is here" (< taller (* 0.8 paired)) {:before paired :after taller})
      taller)))

(defn- side-by-side [page]
  (p/let [_ (harness/lift-page! page changed-page "util")
          plain (aspect page changed-page)
          _ (point-at! page changed-page)
          _ (press-toggle! page)
          shown (harness/state-becomes! page [:side-by-side] seq)
          paired (aspect-becomes! page #(< (* 1.6 plain) %))
          dock-left (dom/evaluate page "() => document.querySelector('.hud-dock').getBoundingClientRect().left")
          right-edge #(p/let [[x _ half-width] (harness/screen-of page changed-page)] (+ x half-width))
          _ (wait/until #(p/let [right (right-edge)] (<= right dock-left)) 5000)
          right (right-edge)]
    (check! "Ctrl+Shift+D puts the last commit's code beside a changed page's own" (= #{changed-page} shown) shown)
    (check! "which makes room for both" (< (* 1.6 plain) paired) {:plain plain :paired paired})
    (check! "clear of the panes when the page was brought closer" (<= right dock-left) {:right right :dock dock-left})
    (p/let [taller (new-text page paired)]
      (p/let [_ (point-at! page changed-page)
              _ (.press (.-keyboard page) "Control+f")
              editing (harness/state-becomes! page [:editing :namespace-id] some?)
              columns (harness/state-at page [:editing :columns])
              edited (aspect-becomes! page #(< % (* 0.8 taller)))
              ;; The first closes the find bar.
              _ (.press (.-keyboard page) "Escape")
              _ (harness/state-becomes! page [:find :open?] not)
              _ (harness/dispatch! page [:end-editing])
              _ (harness/state-becomes! page [:editing] nil?)
              after-editing (aspect-becomes! page #(near? taller %))
              _ (harness/dispatch! page [:set-color-layers [:folder]])
              without-layer (aspect-becomes! page #(< % (* 0.8 taller)))
              _ (harness/dispatch! page [:set-color-layers [:changes]])
              with-layer (aspect-becomes! page #(near? taller %))]
        (check! "editing the page shows it on its own, in its own columns"
                (and (= changed-page editing) (= 1 columns) (< edited (* 0.8 taller)))
                {:editing editing :columns columns :edited edited :before taller})
        (check! "and side by side again after" (near? taller after-editing) after-editing)
        (check! "it goes and comes with the Changes layer"
                (and (< without-layer (* 0.8 taller)) (near? taller with-layer))
                [without-layer with-layer])
        (p/let [_ (harness/still! page)
                _ (point-at! page changed-page)
                _ (press-toggle! page)
                put-away (harness/state-becomes! page [:side-by-side] empty?)
                back (aspect-becomes! page #(near? without-layer %))]
          (check! "the same keys put it away" (and (empty? put-away) (near? without-layer back))
                  {:shown put-away :aspect back :alone without-layer}))))))

(defn- elsewhere [page]
  (p/let [_ (harness/dispatch! page [:frame-all])
          _ (harness/still! page)
          _ (dom/evaluate page "() => { window.keysTaken = null; window.addEventListener('keydown', event => { if (event.code === 'KeyD') window.keysTaken = event.defaultPrevented; }); }")
          _ (point-at! page "orchard.soil")
          _ (press-toggle! page)
          taken (dom/evaluate page "() => window.keysTaken")
          shown (harness/state-at page [:side-by-side])]
    (check! "over an unchanged page the keys are VS Code's" (and (false? taken) (empty? shown)) {:taken taken :shown shown})))

(defn- in-the-grid [page]
  (p/let [in-the-cloud (harness/screen-of page "orchard.core")
          _ (harness/dispatch! page [:pin {:kind :page :id "orchard.core"}])
          _ (wait/until #(p/let [found (harness/screen-of page "orchard.core")] (not= in-the-cloud found)) 5000)
          _ (harness/still! page)
          alone (aspect page "orchard.core")
          _ (point-at! page "orchard.core")
          _ (press-toggle! page)
          _ (harness/state-becomes! page [:side-by-side] seq)
          _ (wait/until #(p/let [found (aspect page "orchard.core")] (< (* 1.5 alone) found)) 5000)
          paired (aspect page "orchard.core")]
    (check! "a page in the grid goes side by side too" (< (* 1.5 alone) paired) {:alone alone :paired paired})))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "simple" :changes "demo"})
           _ (harness/dispatch! page [:set-color-layers [:changes]])
           _ (harness/still! page)
           _ (boxes-with-the-layer page)
           _ (harness/lift-page! page changed-page "util")
           _ (holding page)
           _ (harness/dispatch! page [:frame-all])
           _ (harness/still! page)
           _ (side-by-side page)
           _ (elsewhere page)
           _ (in-the-grid page)
           errors (harness/errors page)]
     (check! "the cloud raises no page errors" (empty? errors) errors))))
