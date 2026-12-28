(ns vscode-review
  "Reviewing what changed since the last commit, asked for by a command, a
  menu, and an agent, and adding a slide to a tour from a page."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private util-path "src/demo/util.cljc")

(def ^:private core-path "src/demo/core.cljc")

(def ^:private review-path "tours/uncommitted.tour.edn")

(defn- on-disk? [folder file-path words]
  (string/includes? (fixtures/read-text folder file-path) words))

(defn- comes-to-disk? [folder file-path words]
  (wait/until #(p/resolved (on-disk? folder file-path words)) 10000))

(defn- replace-in! [folder file-path words others]
  (fixtures/write! folder file-path (string/replace (fixtures/read-text folder file-path) words others)))

(defn- press! [frame label]
  (dom/click-text! frame ".card-choices .choice" label))

(defn- stands? [frame words]
  (wait/until #(p/let [found (dom/texts frame ".card-choices .standing")] (= words (first found))) 10000))

(defn- titles-become! [frame wanted]
  (wait/until #(p/let [titles (dom/texts frame ".slide-title")]
                 ;; The number and the standing are in it too.
                 (when (and (= (count wanted) (count titles)) (every? true? (map string/includes? titles wanted))) (vec titles)))
              15000))

(defn- marks-become! [frame wanted]
  (wait/until #(p/let [marks (dom/texts frame ".small-slide .standing")] (when (= wanted (vec marks)) (vec marks))) 10000))

(defn- leave! [frame selector]
  (p/do (dom/click! frame selector)
        (wait/until #(dom/visible? frame ".tours-button") 10000)))

(defn- asked-by-command [page frame folder]
  (p/let [_ (vscode/run-command! page "CodeCloud: Review Changes as a Tour")
          titles (titles-become! frame ["area in core.cljc" "names.cljc is new" "“round-to” is now “rounded”" "README.md is gone"])
          invited (dom/present? frame ".tour-invitation")
          _ (dom/click! frame ".overview-begin")
          _ (dom/text-becomes! frame ".board-card .card-title" "area in core.cljc")
          note (dom/text frame ".board-note")
          _ (press! frame "Reject")
          rejected (stands? frame "Rejected")
          unsaved (on-disk? folder core-path "(* depth width)")
          _ (dom/click! frame ".card-forward")
          old-code (comes-to-disk? folder core-path "(* width depth)")
          _ (dom/text-becomes! frame ".board-card .card-title" "is new")
          _ (dom/click! frame ".card-forward")
          _ (dom/text-becomes! frame ".board-card .card-title" "is now")
          _ (press! frame "Accept")
          accepted (stands? frame "Accepted")]
    (check! "the command gives a tour of what has changed, a new name being one slide, and what is gone the last" (some? titles) titles)
    (check! "to which nobody is invited" (not invited))
    (check! "Reject puts the old code back, saved on leaving the slide" (and rejected unsaved old-code (string/blank? note)) [rejected unsaved old-code note])
    (check! "Accept leaves the files as they are"
            (and accepted (on-disk? folder util-path "(defn rounded [") (on-disk? folder core-path "util/rounded"))
            [accepted (fixtures/read-text folder util-path)])))

(defn- answered-before [page frame folder]
  (p/let [_ (leave! frame ".board-card .board-leave")
          _ (dom/click! frame ".tours-button")
          _ (dom/click-text! frame ".hud-tours .tour-start" "uncommitted")
          ;; It goes on at the slide where it was left.
          _ (dom/click! frame ".card-overview")
          marks (marks-become! frame ["Rejected" "" "Accepted" ""])
          _ (dom/click! frame ".small-slide:nth-child(1) .slide-open")
          _ (stands? frame "Rejected")
          _ (press! frame "Undo")
          _ (dom/click! frame ".card-overview")
          new-code (comes-to-disk? folder core-path "(* depth width)")
          _ (leave! frame ".board-overview .board-leave")
          _ (replace-in! folder core-path "(* depth width)" "(* 1 depth width)")
          _ (dom/text-becomes! frame ".review-changes" "Review 4 changed files")
          ;; Until the cloud has read the file again.
          _ (wait/pause 2500)
          _ (dom/click! frame ".review-changes")
          again (marks-become! frame ["Open" "" "Accepted" ""])]
    (check! "opened again, the tour knows what was picked" (some? marks) marks)
    (check! "and Undo brings a rejected change back" new-code (fixtures/read-text folder core-path))
    (check! "asked for again, only a change that is as before keeps its answer" (some? again)
            [again (fixtures/read-text folder "tours/uncommitted.answers.edn")])))

(defn- asked-by-an-agent [frame session folder]
  (p/let [told (agent/call-tool! session "tour_changes" {})
          _ (agent/call-tool! session "tour_cards" {:tour review-path :cards [{:title "area in core.cljc" :say "It is **faster** so."}]})
          _ (dom/click! frame ".small-slide:nth-child(1) .slide-open")
          said (dom/text-becomes! frame ".board-card .prose strong" "faster")
          offered (dom/text-becomes! frame ".card-choices" "Reject")
          _ (leave! frame ".board-card .board-leave")
          made (agent/call-tool! session "tour_cards" {:tour "tours/mine.tour.edn" :title "What I did"
                                                       :cards [{:title "The area" :change [{:file core-path :made ["area"]}]}]})
          text (fixtures/read-text folder "tours/mine.tour.edn")]
    (check! "an agent can ask for it too, and hears of its slides" (string/includes? told "1. area in core.cljc (8 lines): 1 line added, 1 line removed.") told)
    (check! "and says why on each, the rest staying as it is" (and said offered) [said offered])
    (check! "or shows a change of its own by its place" (and (string/includes? text "(* width depth)") (string/includes? text "(* 1 depth width)")) [made text])))

(defn- added [page frame folder]
  (p/let [_ (vscode/open-file! page util-path)
          _ (vscode/run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          {:keys [x y width height]} (dom/box frame "canvas")
          ;; Once the flight has brought the page there.
          items (wait/until #(p/let [_ (.press (.-keyboard page) "Escape")
                                     _ (.click (.-mouse page) (+ x (/ width 2)) (+ y (/ height 2)) #js {:button "right"})
                                     _ (wait/pause 500)
                                     items (dom/texts frame ".hud-menu.is-open .menu-item")]
                               (when (some (fn [item] (string/includes? item "Add to a tour")) items) items))
                            20000)
          _ (dom/click-text! frame ".hud-menu .menu-item" "Add to a tour")
          rows (vscode/pick-choice! page "mine")
          written (comes-to-disk? folder "tours/mine.tour.edn" "{:title \"util.cljc\"")
          opened (wait/until #(p/let [tabs (dom/texts page ".tab")] (some (fn [tab] (string/includes? tab "mine.tour.edn")) tabs)) 10000)]
    (check! "a page's menu offers to review it and to add it to a tour" (some #(string/includes? % "Review its changes") items) (vec items))
    (check! "which asks for the tour, writes the slide, and opens it beside" (and rows written opened)
            [rows written opened (fixtures/read-text folder "tours/mine.tour.edn")])))

(defn- left-alone [page frame folder]
  (p/let [text (fixtures/read-text folder review-path)
          _ (vscode/open-file! page review-path)
          _ (.type (.-keyboard page) ";")
          _ (vscode/run-command! page "CodeCloud: Review Changes as a Tour")
          told (dom/text-becomes! frame ".hud-notices" "uncommitted.tour.edn has unsaved changes")]
    (check! "a review leaves its file alone while that has unsaved changes" (and told (= text (fixtures/read-text folder review-path)))
            [told (fixtures/read-text folder review-path)])))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo" "demo-review")
           _ (replace-in! folder core-path "(floor-area))" "(floor-area)\n  (util/round-to 1 2))")
           ;; As the guide says. The tour has to show all the same.
           _ (fixtures/write! folder ".gitignore" "tours/uncommitted.*\n")
           _ (fixtures/commit! folder "Round something")
           _ (replace-in! folder util-path "round-to" "rounded")
           _ (replace-in! folder core-path "round-to" "rounded")
           _ (replace-in! folder core-path "(* width depth)" "(* depth width)")
           _ (fixtures/write! folder "src/demo/names.cljc" "(ns demo.names)\n\n(def hall :hall)\n")
           _ (.rmSync fs (path/join folder "README.md"))
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           {:keys [page] :as editor} (vscode/launch! folder (assoc settings "codecloud.zoomOutThreshold" 100) options)
           frame (vscode/enter-cloud! page)]
     (p/do (asked-by-command page frame folder)
           (answered-before page frame folder)
           (p/let [session (vscode/connect-stand-in! editor config-file)]
             (asked-by-an-agent frame session folder)
             (agent/close! session))
           (added page frame folder)
           (left-alone page frame folder)))))
