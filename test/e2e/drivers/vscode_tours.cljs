(ns vscode-tours
  "Tour files found, followed, and made in a real editor."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private saving-path "tours/saving.tour.edn")

(defn- tour-text [title]
  (str "{:title \"" title "\"\n"
       " :cards [{:title \"Rounding\" :code [{:file \"src/demo/util.cljc\" :show [[1 4]]}] :say \"How it rounds.\"}\n"
       "         {:title \"The end\" :say \"Thanks.\"}]}\n"))

(defn- invited-in-the-cloud [frame folder]
  (p/let [_ (fixtures/write! folder saving-path (tour-text "Saving"))
          notice (dom/text-becomes! frame ".tour-invitation" "Saving")
          _ (dom/click-text! frame ".tour-invitation button" "Start")
          title (dom/text-becomes! frame ".overview-title" "Saving")
          _ (dom/click! frame ".overview-begin")
          card (dom/text-becomes! frame ".board-card .card-title" "Rounding")
          note (dom/text frame ".board-note")]
    (check! "a tour written by another program invites the person" (some? notice) notice)
    (check! "Start opens it on the board" (some? title) title)
    (check! "its first slide finds its code" (and card (string/blank? note)) [card note])))

(defn- followed [page frame folder]
  (p/let [_ (fixtures/write! folder saving-path (string/replace (tour-text "Saving") "Rounding" "Rounding up"))
          changed (dom/text-becomes! frame ".board-card .card-title" "Rounding up")
          _ (fixtures/write! folder saving-path (str (tour-text "Saving") "}"))
          problem (dom/text-becomes! frame ".board-problem li" "Line 4: ")
          _ (dom/click! frame ".board-problem .action-button")
          opened (wait/until #(p/let [tabs (dom/texts page ".tab")]
                                (some (fn [tab] (when (string/includes? tab "saving.tour.edn") tab)) tabs))
                             10000)
          _ (fixtures/write! folder saving-path (tour-text "Saving"))
          mended (dom/text-becomes! frame ".board-card .card-title" "Rounding")
          told (wait/until #(p/let [shown (dom/visible? frame ".board-problem")] (not shown)) 10000)]
    (check! "the board follows the file as it is saved" (some? changed) changed)
    (check! "a mistake is told with its line" (some? problem) problem)
    (check! "Open the file opens it beside the cloud" (some? opened) opened)
    (check! "and mending it clears that" (and mended told) [mended told])))

(defn- remembered
  "Resolves to the cloud's frame after a reload, with the Tours pane open."
  [page frame]
  (p/let [_ (dom/click! frame ".board-card .board-leave")
          _ (wait/until #(dom/visible? frame ".tours-button") 10000)
          _ (vscode/run-command! page "Developer: Reload Window")
          _ (wait/pause 4000)
          frame (vscode/enter-cloud! page)
          _ (wait/until #(dom/visible? frame ".tours-button") 20000)
          _ (dom/click! frame ".tours-button")
          place (dom/text-becomes! frame ".hud-tours .tour-place" "Slide 1 of 2")]
    (check! "after a reload the Tours pane says where the tour was left" (some? place) place)
    frame))

(defn- made [page frame folder]
  (p/let [listed (dom/text-becomes! frame ".hud-tours .tour-name" "saving")
          _ (fs/rmSync (path/join folder "tours") #js {:recursive true})
          emptied (wait/until #(dom/visible? frame ".tours-empty") 10000)
          _ (dom/click! frame ".new-tour")
          _ (vscode/answer-input! page "What the tour is about" "How halving works")
          shown (dom/text-becomes! frame ".overview-title" "How halving works")
          tour-file (path/join folder "tours" "how-halving-works.tour.edn")
          ;; Long enough for an invitation to have come.
          _ (wait/pause 1500)
          invited (dom/present? frame ".tour-invitation")]
    (check! "the Tours pane lists the tours of the folder" (some? listed) listed)
    (check! "and forgets them when their folder is deleted" emptied)
    (check! "New tour asks for a title, makes the file, and shows it" (and shown (fs/existsSync tour-file)) shown)
    (check! "and nobody is invited to a tour they made" (not invited))))

(defn- invited-in-the-editor [page folder]
  (p/let [_ (vscode/run-command! page "View: Close All Editors")
          _ (wait/pause 1000)
          _ (fixtures/write! folder "notes/late.tour.edn" (tour-text "Late news"))
          asked (wait/until #(p/let [found (vscode/notifications page)]
                               (some (fn [text] (when (string/includes? text "Late news, 2 slides") text)) found))
                            15000)
          _ (dom/click-text! page ".notification-list-item .monaco-button" "Start")
          frame (vscode/cloud-frame page)
          title (when frame (dom/text-becomes! frame ".overview-title" "Late news"))]
    (check! "with the cloud closed, VS Code asks instead" (some? asked) asked)
    (check! "and Start opens the cloud on the tour" (some? title) title)))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           {:keys [page]} (vscode/launch! folder)
           frame (vscode/enter-cloud! page)]
     (p/let [_ (invited-in-the-cloud frame folder)
             _ (followed page frame folder)
             frame (remembered page frame)
             _ (made page frame folder)]
       (invited-in-the-editor page folder)))))
