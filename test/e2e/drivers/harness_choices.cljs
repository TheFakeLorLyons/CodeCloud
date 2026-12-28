(ns harness-choices
  "Picking on a tour's slides: red and green lines, the buttons and their
  number keys, marks, and accepting many at once. The harness plays the
  host, which vscode-choices tests."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private tour-path "test/e2e/fixtures/mending.tour.edn")

(defn- buttons [page]
  (p/let [labels (dom/texts page ".card-choices .choice")]
    ;; The key that presses each comes before its label.
    (mapv #(subs % 1) labels)))

(defn- buttons-become! [page wanted]
  (wait/until #(p/let [labels (buttons page)] (when (= wanted labels) labels)) 5000))

(defn- standing [page]
  (dom/text page ".card-choices .standing"))

(defn- marks [page]
  (p/let [found (dom/texts page ".small-slide .standing")]
    (vec found)))

(defn- tinted?
  "Whether the code has a red part and a green one, as wanted. One look can
  take eight seconds while the slide is drawn in software."
  [page red? green?]
  (let [least-share 0.01
        patience-milliseconds 30000]
    (wait/until #(p/let [area (dom/box page ".board-code")
                         {:keys [reddish greenish]} (pixels/stats page area)]
                   (= [red? green?] [(> reddish least-share) (> greenish least-share)]))
                patience-milliseconds)))

(defn- accepting [page]
  (p/let [_ (harness/dispatch! page [:start-tour tour-path])
          _ (wait/until #(dom/visible? page ".overview-title") 5000)
          marks-before (marks page)
          _ (dom/press! page "ArrowRight")
          offered (buttons-become! page ["Accept" "Modify" "Reject"])
          proposed (tinted? page true true)
          _ (dom/press! page "1")
          after (buttons-become! page ["Next" "Modify" "Undo"])
          stands (standing page)
          made (tinted? page false true)
          _ (dom/press! page "3")
          undone (buttons-become! page ["Accept" "Modify" "Reject"])
          again (tinted? page true true)
          _ (dom/press! page "1")
          accepted-again (buttons-become! page ["Next" "Modify" "Undo"])
          _ (dom/press! page "3")
          _ (buttons-become! page ["Accept" "Modify" "Reject"])
          _ (dom/press! page "3")
          _ (buttons-become! page ["Next" "Undo"])
          rejected (standing page)
          plain (tinted? page false false)]
    (check! "every card with choices is open at first" (= (repeat 5 "Open") marks-before) marks-before)
    (check! "a change can be accepted, modified, or rejected" (some? offered) offered)
    (check! "its old lines are red and its new ones green" proposed)
    (check! "1 accepts it, and 1 goes on from there" (and after (= "Accepted" stands)) [after stands])
    (check! "then only the new lines show, in green" made)
    (check! "Undo brings the proposal back" (and undone again) [undone again])
    (check! "and one press accepts it again" (some? accepted-again) accepted-again)
    (check! "rejected, the code shows as it was" (and (= "Rejected" rejected) plain) [rejected plain])))

(defn- own-options [page]
  (p/let [_ (dom/press! page "1")
          offered (buttons-become! page ["Accept" "Drop water" "Reject" "See clamp first"])
          _ (dom/click-text! page ".card-choices .choice" "Drop water")
          trying (wait/until #(dom/present? page ".choice.is-trying") 5000)
          only-red (tinted? page true false)
          not-yet (standing page)
          _ (dom/click-text! page ".card-choices .choice" "Drop water")
          _ (buttons-become! page ["Next" "Modify" "Undo"])
          made (standing page)
          _ (dom/press! page "3")
          _ (buttons-become! page offered)
          _ (dom/press! page "4")
          gone-to (harness/state-becomes! page [:tour :slide] #(= 1 %))]
    (check! "a card can have options of its own" (some? offered) offered)
    (check! "the first press shows an option's change" (and trying only-red (nil? not-yet)) [trying only-red not-yet])
    (check! "the second makes it" (= "Drop water" made) made)
    (check! "an option can go to another slide" (= 1 gone-to) gone-to)))

(defn- misfit [page]
  (p/let [_ (harness/dispatch! page [:go-to-slide 4])
          note (wait/until #(p/let [text (dom/text page ".board-note")] (when-not (string/blank? text) text)) 5000)
          _ (dom/press! page "1")
          notice (wait/until #(dom/text page ".hud-notices .notice") 5000)
          stands (standing page)]
    (check! "a change that doesn't fit the code says why"
            (= "This change can't be made. “(defn squash [x]” isn't in src/orchard/util.clj." note) note)
    (check! "and accepting it changes nothing" (and notice (nil? stands)) [notice stands])))

(defn- many-at-once [page]
  (p/let [_ (dom/press! page "Home")
          _ (wait/until #(dom/visible? page ".overview-many") 5000)
          before (marks page)
          kinds (dom/texts page ".many-kind")
          _ (dom/click! page ".small-slide:nth-child(3) .slide-choose")
          accepts (wait/until #(p/let [labels (dom/texts page ".overview-many .choice")] (when (= ["Accept 1"] (vec labels)) labels)) 5000)
          still-here (harness/state-at page [:tour :slide])
          _ (dom/click-text! page ".overview-many .choice" "Accept 1")
          after (wait/until #(p/let [found (marks page)] (when (= "Accepted" (nth found 2)) found)) 5000)
          undoes (dom/texts page ".overview-many .choice")
          open (dom/text page ".many-open")]
    (check! "the first slide marks how each card stands"
            (= ["Rejected" "See clamp first" "Open" "Open" "Open"] before) before)
    (check! "and offers all changes, or those of a kind" (= ["All 4" "bug 1" "question 1" "naming 2"] (vec kinds)) kinds)
    (check! "a box chooses a card without going to it" (and accepts (= 0 still-here)) [accepts still-here])
    (check! "those chosen are accepted together, and can be undone together"
            (and after (= ["Undo 1"] (vec undoes)) (= "2 open" open)) [after undoes open])))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:sky "day" :tours tour-path})
           _ (harness/still! page)]
     (p/do (accepting page)
           (own-options page)
           (misfit page)
           (many-at-once page)
           (p/let [sent (harness/sent page)
                   errors (harness/errors page)]
             (check! "the host hears of every slide left" (some #{:view/leave-slide} sent) sent)
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
