(ns harness-history
  "The history bar, and what a page of an earlier commit does."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private changed-page
  "Its text differs from now in every commit but the newest and the first."
  "orchard.harvest")

(def ^:private changed-path "src/orchard/harvest.clj")

(defn- shown! [page snapshot-id]
  (harness/state-becomes! page [:snapshot :id] #(= snapshot-id %)))

(defn- now! [page]
  (p/do (harness/dispatch! page [:select-snapshot :working-tree])
        (shown! page :working-tree)))

(defn- press! [page key-name]
  (.press (.-keyboard page) key-name))

(defn- stepping [page shas]
  (p/let [_ (press! page "ArrowLeft")
          stepped (shown! page (first shas))
          caption (wait/until #(p/let [text (dom/text page ".snapshot-caption")]
                                 (when (and text (not (string/includes? text "Working tree"))) text))
                              5000)
          _ (press! page "ArrowRight")
          back (shown! page :working-tree)]
    (check! "the bundle's commits reach the timeline" (= 7 (count shas)) (count shas))
    (check! "a step back shows the commit before the working tree" (= (first shas) stepped) stepped)
    (check! "the caption names the commit shown" (some? caption) caption)
    (check! "a step forward comes back to the working tree" (= :working-tree back) back)))

(defn- clicking-the-bar
  "A third of the way from one tick to the next, where there is only the line."
  [page shas]
  (p/let [ticks (dom/evaluate page "() => [...document.querySelectorAll('.timeline-tick')].map(tick => { const box = tick.getBoundingClientRect(); return [box.left + box.width / 2, box.top + box.height / 2]; })")
          [[left y] [right]] (take 2 (js->clj ticks))
          _ (.click (.-mouse page) (+ left (/ (- right left) 3)) y)
          nearest (shown! page (last shas))
          _ (now! page)]
    (check! "a click beside a tick shows its commit" (= (last shas) nearest) nearest)))

(defn- keys-after-a-checkbox [page shas]
  (p/let [_ (press! page "a")
          _ (harness/state-becomes! page [:arrange-open?] true?)
          _ (dom/click! page ".hud-arrange input[type=checkbox]")
          _ (press! page "ArrowLeft")
          stepped (shown! page (first shas))
          _ (dom/click! page ".hud-arrange input[type=checkbox]")
          _ (press! page "a")
          closed (harness/state-becomes! page [:arrange-open?] false?)
          _ (now! page)]
    (check! "the arrows step through history while a checkbox has the focus" (= (first shas) stepped) stepped)
    (check! "and letters reach the cloud" (false? closed) closed)))

(defn- playback [page shas]
  (p/let [_ (dom/click! page ".play-button")
          oldest (shown! page (last shas))
          next-one (shown! page (last (butlast shas)))
          playing (harness/state-at page [:playing?])
          _ (dom/click! page ".play-button")
          stopped (harness/state-becomes! page [:playing?] false?)
          _ (now! page)]
    (check! "the play button plays the history from its oldest commit"
            (and playing (= [(last shas) (last (butlast shas))] [oldest next-one]))
            [oldest next-one])
    (check! "and pauses it" (false? stopped))))

(defn- unread-commit [page shas]
  (p/let [_ (dom/click! page ".play-button")
          _ (harness/deliver! page {:type :host/snapshot-unread :snapshot-id (last shas)})
          requested (harness/state-becomes! page [:requested-snapshot-id] #(= :working-tree %))
          playing (harness/state-at page [:playing?])]
    (check! "a commit that cannot be read leaves what shows and stops the playing"
            (and (= :working-tree requested) (false? playing))
            [requested playing])))

(defn- lifted-in-history! [page sha]
  (p/let [_ (harness/dispatch! page [:select-snapshot sha])
          _ (shown! page sha)
          _ (harness/still! page)]
    (harness/lift-page! page changed-page "harvest")))

(defn- reading-only [page]
  (p/let [[x y] (harness/point-of page changed-page changed-path 5 8)
          _ (.click (.-mouse page) x y)
          notices (harness/state-becomes! page [:notices] seq)
          _ (.click (.-mouse page) x y)
          pending-click-milliseconds 400
          _ (wait/pause pending-click-milliseconds)
          still-one (harness/state-at page [:notices])
          focused (harness/state-at page [:focused-id])
          editing (harness/state-at page [:editing])
          _ (harness/dispatch! page [:dismiss-notice 0])]
    (check! "a click on old code says history is read-only, once"
            (and (string/includes? (first notices) "read-only") (= notices still-one) (nil? editing))
            still-one)
    (check! "and leaves the page where it is" (= changed-page focused) focused)))

(defn- jumping-to-now [page sha]
  (p/let [point (harness/point-of page changed-page changed-path 5 10)
          _ (harness/click-holding! page point ["Control"])
          now (shown! page :working-tree)
          _ (harness/still! page)
          util (harness/screen-of page "orchard.util")
          _ (press! page "Alt+ArrowLeft")
          then (shown! page sha)
          _ (harness/still! page)
          harvest (harness/screen-of page changed-page)]
    (check! "Ctrl+click on a name in old code flies to its definition now"
            (and (= :working-tree now) util (harness/near-center? util))
            [now util])
    (check! "Alt+Left returns to the commit, where the jump began"
            (and (= sha then) harvest (harness/near-center? harvest))
            [then harvest])))

(defn- aspect [page]
  (p/let [[_ _ half-width half-height] (harness/screen-of page changed-page)]
    (/ half-width half-height)))

(defn- press-toggle! [page]
  (let [^js keyboard (.-keyboard page)]
    (p/let [[x y] (harness/screen-of page changed-page)
            _ (.move (.-mouse page) x (inc y))
            _ (.move (.-mouse page) x y)
            _ (harness/state-becomes! page [:hovered-id] #(= changed-page %))
            _ (.down keyboard "Control")
            _ (.down keyboard "Shift")
            _ (.press keyboard "d")
            _ (.up keyboard "Shift")]
      (.up keyboard "Control"))))

(defn- beside-now [page shas]
  (p/let [_ (lifted-in-history! page (second shas))
          alone (aspect page)
          wide? #(p/let [found (aspect page)] (< (* 1.5 alone) found))
          narrow? #(p/let [found (aspect page)] (< found (* 1.5 alone)))
          _ (press-toggle! page)
          paired (wait/until wide? 5000)
          _ (press! page "ArrowRight")
          _ (shown! page (first shas))
          same (wait/until narrow? 5000)
          _ (press! page "ArrowLeft")
          _ (shown! page (second shas))
          differing (wait/until wide? 5000)
          _ (harness/dispatch! page [:pin {:kind :page :id changed-page}])
          _ (harness/still! page)
          in-the-grid (wait/until wide? 5000)
          _ (press-toggle! page)
          put-away (wait/until narrow? 5000)
          _ (harness/dispatch! page [:unpin {:kind :page :id changed-page}])]
    (check! "Ctrl+Shift+D in an earlier commit puts the code now beside the page" paired)
    (check! "stepping to a commit where the page is the same as now shows it once" same)
    (check! "and back to one where it differs, side by side again" differing)
    (check! "in the grid too" in-the-grid)
    (check! "the same keys put it away" put-away)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "simple"})
           _ (harness/still! page)
           commits (harness/state-at page [:commits])
           shas (mapv :sha commits)]
     (p/do (stepping page shas)
           (clicking-the-bar page shas)
           (keys-after-a-checkbox page shas)
           (playback page shas)
           (unread-commit page shas)
           (lifted-in-history! page (second shas))
           (reading-only page)
           (jumping-to-now page (second shas))
           (beside-now page shas)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)))))
