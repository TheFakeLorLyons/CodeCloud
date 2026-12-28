(ns vscode-choices
  "Changes a tour proposes, made in real files, typed on, taken back, and
  saved on leaving the slide."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private util-path "src/demo/util.cljc")

(def ^:private core-path "src/demo/core.cljc")

(def ^:private notes-path "notes/words.qmd")

(def ^:private tour-text
  "The notes are in no cloud, since CodeCloud doesn't know their kind."
  (pr-str {:title "Mending"
           :cards [{:title "Two files at once"
                    :code [{:file util-path :show ['round-to]}]
                    :change [{:file util-path :old "(defn round-to [" :new "(defn rounded ["}
                             {:file core-path :old "(* width depth)" :new "(* depth width)"}
                             {:file core-path :old ":study [3 3]" :new ":study [3 30]\n   :attic [1 1]"}]}
                   {:title "First typo" :kind :typo :change [{:file notes-path :old "Teh first" :new "The first"}]}
                   {:title "Second typo" :kind :typo :change [{:file notes-path :old "secnd" :new "second"}]}
                   {:title "A larger hall" :change [{:file core-path :old ":hall [2 6]" :new ":hall [3 6]"}]}]}))

(defn- on-disk? [folder file-path words]
  (string/includes? (fixtures/read-text folder file-path) words))

(defn- comes-to-disk? [folder file-path & all-words]
  (wait/until #(p/resolved (every? (partial on-disk? folder file-path) all-words)) 10000))

(defn- answers [folder]
  (let [answers-path "tours/mending.answers.edn"]
    (when (fs/existsSync (path/join folder answers-path))
      (fixtures/read-text folder answers-path))))

(defn- press! [frame label]
  (dom/click-text! frame ".card-choices .choice" label))

(defn- stands? [frame words]
  (wait/until #(p/let [found (dom/texts frame ".card-choices .standing")] (= words (first found))) 10000))

(defn- open-again? [frame]
  (wait/until #(p/let [labels (dom/texts frame ".card-choices .choice")] (string/includes? (str (first labels)) "Accept")) 10000))

(defn- at-card? [frame title]
  (wait/until #(p/let [shown (dom/text frame ".board-card .card-title")] (= title shown)) 10000))

(defn- start! [frame]
  (p/let [_ (wait/until #(dom/visible? frame ".tours-button") 10000)
          ;; The pane comes back after a tour as it was.
          listed (dom/visible? frame ".hud-tours .tour-start")
          _ (when-not listed (dom/click! frame ".tours-button"))
          _ (wait/until #(dom/visible? frame ".hud-tours .tour-start") 10000)
          _ (dom/click-text! frame ".hud-tours .tour-start" "mending")]
    (wait/until #(dom/visible? frame ".hud-board.is-open") 10000)))

(defn- accepted [editor frame folder]
  (p/let [_ (start! frame)
          _ (dom/click! frame ".overview-begin")
          _ (at-card? frame "Two files at once")
          written-before (answers folder)
          _ (press! frame "Accept")
          accepted (stands? frame "Accepted")
          answered (wait/until #(p/resolved (some-> (answers folder) (string/includes? "\"Two files at once\" {:picked :accept}"))) 5000)
          still-as-it-was (and (on-disk? folder util-path "round-to") (on-disk? folder core-path "(* width depth)"))
          ;; Until the cloud has read the file again, under the new name.
          _ (wait/pause 2500)
          note (dom/text frame ".board-note")
          _ (press! frame "Next")
          _ (at-card? frame "First typo")
          util-saved (comes-to-disk? folder util-path "(defn rounded [")
          core-saved (comes-to-disk? folder core-path "(* depth width)" ":study [3 30]\n   :attic [1 1]\n   :hall [2 6]})")
          log (vscode/extension-log editor)]
    (check! "a tour only looked at writes nothing" (nil? written-before) written-before)
    (check! "Accept makes the change, and the answers file says so" (and accepted answered) [accepted answered])
    (check! "nothing is saved while the slide shows" still-as-it-was)
    (check! "a definition that the change renamed is still found" (string/blank? note) note)
    (check! "leaving the slide saves every file it changed" (and util-saved core-saved) [util-saved core-saved log])))

(defn- undone [frame folder]
  (p/let [_ (dom/click! frame ".card-back")
          _ (at-card? frame "Two files at once")
          remembered (stands? frame "Accepted")
          _ (press! frame "Undo")
          open-again (open-again? frame)
          _ (dom/click! frame ".card-forward")
          util-back (comes-to-disk? folder util-path "(defn round-to [")
          core-back (comes-to-disk? folder core-path "(* width depth)" ":study [3 3]\n   :hall [2 6]})")]
    (check! "Undo puts the old lines back, and the card is open again" (and remembered open-again) [remembered open-again])
    (check! "in the files too" (and util-back core-back) [util-back core-back])
    (check! "and the answer is gone" (not (string/includes? (str (answers folder)) ":picked")) (answers folder))))

(defn- many-at-once [frame folder]
  (p/let [no-note (wait/until #(p/let [note (dom/text frame ".board-note")] (string/blank? note)) 5000)
          _ (dom/click! frame ".card-overview")
          _ (wait/until #(dom/visible? frame ".overview-many") 5000)
          _ (dom/click-text! frame ".many-kind" "typo 2")
          _ (wait/until #(p/let [labels (dom/texts frame ".overview-many .choice")] (= ["Accept 2"] (vec labels))) 5000)
          _ (dom/click-text! frame ".overview-many .choice" "Accept 2")
          marked (wait/until #(p/let [marks (dom/texts frame ".small-slide .standing")]
                                (= ["Open" "Accepted" "Accepted" "Open"] (vec marks)))
                             10000)
          _ (dom/click! frame ".small-slide:nth-child(4) .slide-open")
          saved (comes-to-disk? folder notes-path "The first line.\nThe second line.\n")]
    (check! "a file the cloud leaves out shows on a slide" no-note)
    (check! "all of one kind are accepted together" marked)
    (check! "and saved" saved (fixtures/read-text folder notes-path))))

(defn- slide-has-keys! [frame]
  (wait/until #(dom/evaluate frame "() => document.hasFocus() && document.activeElement?.tagName === 'TEXTAREA'") 10000))

(defn- modified [page frame folder]
  (p/let [_ (at-card? frame "A larger hall")
          _ (press! frame "Modify")
          changed (stands? frame "Changed")
          keyed (slide-has-keys! frame)
          opened (dom/present? page ".tab.active[aria-label*='core.cljc']")
          _ (.press (.-keyboard page) "Control+z")
          reopened (open-again? frame)
          _ (press! frame "Modify")
          _ (stands? frame "Changed")
          _ (slide-has-keys! frame)
          _ (.press (.-keyboard page) "Home")
          _ (.type (.-keyboard page) ":attic 1 " #js {:delay 30})
          _ (wait/pause 1500)
          unsaved (on-disk? folder core-path ":hall [2 6]")
          _ (dom/click! frame ".card-back")
          saved (comes-to-disk? folder core-path ":attic 1 :hall [3 6]")]
    (check! "Modify makes the change and puts the caret in it" (and changed keyed (not opened)) [changed keyed opened])
    (check! "Ctrl+Z there takes it back, and the card is open again" reopened)
    (check! "what is typed on top isn't saved yet" unsaved)
    (check! "and is saved with it on leaving the slide" saved (fixtures/read-text folder core-path))))

(defn- point-at!
  "Moves the pointer down over the slide's code until its cursor says that
  `cursor` is under it, and resolves to whether it did."
  [page frame cursor]
  (p/let [{:keys [x y width height]} (dom/box frame ".board-code")
          step 6]
    (p/loop [down 0]
      (when (< down height)
        (p/let [_ (.move (.-mouse page) (+ x (* 0.5 width)) (+ y down))
                _ (wait/pause 60)
                shown (dom/evaluate frame "() => document.querySelector('.board-code').style.cursor")]
          (if (= cursor shown)
            true
            (p/recur (+ down step))))))))

(defn- opened-beside [page frame]
  (p/let [_ (at-card? frame "Second typo")
          found (point-at! page frame "pointer")
          _ (.down (.-mouse page))
          _ (.up (.-mouse page))
          opened (wait/until #(dom/present? page ".tab.active[aria-label*='words.qmd']") 10000)
          still-touring (dom/visible? frame ".board-card")]
    (check! "a click on the file's name opens it beside the slide" (and found opened still-touring) [found opened still-touring])))

(defn- unsaved-before [page frame folder]
  (p/let [_ (vscode/open-file! page util-path)
          _ (vscode/go-to-line! page 1)
          _ (wait/pause 300)
          _ (.type (.-keyboard page) ";; mine ")
          _ (wait/until #(dom/present? page ".tab.active.dirty") 5000)
          _ (vscode/run-command! page "CodeCloud: Enter Cloud View")
          _ (wait/until #(dom/visible? frame ".card-back") 10000)
          _ (dom/click! frame ".card-overview")
          _ (dom/click! frame ".small-slide:nth-child(1) .slide-open")
          _ (at-card? frame "Two files at once")
          _ (press! frame "Accept")
          _ (stands? frame "Accepted")
          _ (dom/click! frame ".board-card .board-leave")
          core-saved (comes-to-disk? folder core-path "(* depth width)")
          _ (wait/pause 800)]
    (check! "a file with unsaved changes of the person's own stays unsaved"
            (and core-saved (on-disk? folder util-path "(defn round-to [") (not (on-disk? folder util-path ";; mine")))
            [core-saved (fixtures/read-text folder util-path)])))

(defn- opened-again [frame]
  (p/let [_ (start! frame)
          left-at (at-card? frame "Two files at once")
          _ (dom/click! frame ".card-overview")
          marks (wait/until #(p/let [marks (dom/texts frame ".small-slide .standing")] (when (= 4 (count marks)) (vec marks))) 5000)]
    (check! "a tour goes on at the slide where it was left" left-at)
    (check! "a tour opened again knows what was picked" (= ["Accepted" "Accepted" "Accepted" "Changed"] marks) marks)))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo" "demo-choices")
           _ (fixtures/write! folder notes-path "Teh first line.\nThe secnd line.\n")
           _ (fixtures/write! folder "tours/mending.tour.edn" tour-text)
           {:keys [page] :as editor} (vscode/launch! folder)
           frame (vscode/enter-cloud! page)]
     (p/do (accepted editor frame folder)
           (undone frame folder)
           (many-at-once frame folder)
           (modified page frame folder)
           (opened-beside page frame)
           (unsaved-before page frame folder)
           (opened-again frame)))))
