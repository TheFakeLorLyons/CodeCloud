(ns harness-cloud
  "Pages, search, the inspector, and history."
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
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          after (harness/screen-of page "orchard.harvest")]
    (check! "/ opens the search with the keys in its box" (and opened focused) {:opened opened :focused focused})
    (check! "typing lists the matching pages" (some? options))
    (check! "Enter flies to the page found, nearer the middle and larger"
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

(defn- framed-whole?
  "Presses `pressed` and resolves to whether every page then shows."
  [page pressed]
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

(defn- history [page]
  (p/let [commits (harness/state-at page [:commits])
          _ (harness/dispatch! page [:step-history -1])
          stepped (harness/state-becomes! page [:snapshot :id] #(not= :working-tree %))
          caption (wait/until #(p/let [text (dom/text page ".snapshot-caption")]
                                 (when (and text (not (string/includes? text "Working tree"))) text))
                              5000)
          _ (harness/dispatch! page [:step-history 1])
          back (harness/state-becomes! page [:snapshot :id] #(= :working-tree %))]
    (check! "the bundle's commits reach the timeline" (= 7 (count commits)) (count commits))
    (check! "a step back shows the commit before the working tree" (not= :working-tree stepped) stepped)
    (check! "the caption names the commit shown" (some? caption) caption)
    (check! "a step forward comes back to the working tree" (= :working-tree back) back)))

(defn- playback [page]
  (p/let [_ (dom/click! page ".play-button")
          playing (harness/state-becomes! page [:playing?] true?)
          _ (dom/click! page ".play-button")
          stopped (harness/state-becomes! page [:playing?] false?)]
    (check! "the play button plays the history" (true? playing))
    (check! "and pauses it" (false? stopped))
    (harness/dispatch! page [:step-history 99])))

(defn- names-display [page]
  (p/let [_ (.press (.-keyboard page) "n")
          names-only (harness/state-becomes! page [:display-mode] #(= :names %))
          _ (.press (.-keyboard page) "n")
          code (harness/state-becomes! page [:display-mode] #(= :code %))]
    (check! "N shows names only" (= :names names-only) names-only)
    (check! "N again shows the code" (= :code code) code)))

(defn- sky [page]
  (p/let [before (harness/state-at page [:sky-mode])
          _ (harness/dispatch! page [:cycle-sky-mode])
          after (harness/state-becomes! page [:sky-mode] #(not= before %))]
    (check! "the sky cycles to another environment" (not= before after) [before after])))

(defn- wrapping
  "The polyglot cloud's README, whose third line runs past a page's rows."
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
    (check! "the polyglot page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (arrival page)
           (finding page)
           (framing page)
           ;; From afar a click lifts a page; up close it would begin editing.
           (inspecting page)
           (history page)
           (playback page)
           (names-display page)
           (sky page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (wrapping chromium)))))
