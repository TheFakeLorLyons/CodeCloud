(ns harness-review
  "A tour of what changed since the last commit: asked for in the Tours
  pane and in menus, its changes in the files already."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private harvest-path "src/orchard/harvest.clj")

(defn- texts-become! [page selector wanted?]
  (wait/until #(p/let [found (dom/texts page selector)] (when (wanted? (vec found)) (vec found))) 5000))

(defn- buttons-become! [page wanted]
  ;; The key that presses each comes before its label.
  (texts-become! page ".card-choices .choice" #(= wanted (map (fn [label] (subs label 1)) %))))

(defn- asked-in-the-pane [page]
  (p/let [_ (wait/until #(dom/visible? page ".tours-button") 5000)
          _ (dom/click! page ".tours-button")
          button (dom/text-becomes! page ".review-changes" "changed files")
          _ (dom/click! page ".review-changes")
          title (dom/text-becomes! page ".overview-title" "Uncommitted changes")
          titles (dom/texts page ".slide-title")]
    (check! "the Tours pane offers to review what has changed" (= "Review 3 changed files" (str (some-> button string/trim))) button)
    (check! "which gives a tour with a slide for each change" (and title (< 3 (count titles))) [title titles])))

(defn- rejected [page]
  (p/let [_ (dom/press! page "ArrowRight")
          offered (buttons-become! page ["Accept" "Modify" "Reject"])
          note (dom/text page ".board-note")
          path (harness/state-at page [:tour :cards 0 :change 0 :file])
          line-count #(harness/state-at page [:buffers path :lines])
          _ (dom/press! page "3")
          _ (buttons-become! page ["Next" "Undo"])
          rejected (line-count)
          _ (dom/press! page "2")
          again (buttons-become! page ["Accept" "Modify" "Reject"])
          undone (line-count)
          _ (dom/press! page "1")
          accepted (buttons-become! page ["Next" "Modify" "Undo"])
          kept (line-count)]
    (check! "a change made already can be accepted, modified, or rejected" (and offered (string/blank? note)) [offered note])
    (check! "Reject puts the old code back" (and (seq rejected) (not= rejected undone)) [rejected undone])
    (check! "Undo brings the change back" (some? again) again)
    (check! "and Accept leaves the file as it is" (and accepted (= undone kept)) [accepted undone kept])))

(defn- asked-in-a-menu [page]
  (p/let [_ (dom/press! page "Escape")
          _ (wait/until #(dom/visible? page ".hud-toolbar") 5000)
          items (fn [menu]
                  (p/let [_ (harness/dispatch! page [:open-menu menu])
                          _ (wait/until #(dom/visible? page ".hud-menu.is-open") 5000)]
                    (dom/texts page ".menu-item")))
          offered? (fn [items label] (boolean (some #(string/includes? % label) items)))
          unchanged (items {:kind :page :id "orchard.weather" :x 200 :y 200})
          folder (items {:kind :folder :path "src/orchard" :x 200 :y 200})
          changed (items {:kind :page :id "orchard.harvest" :x 200 :y 200})
          _ (dom/click-text! page ".menu-item" "Review its changes")
          _ (dom/text-becomes! page ".overview-title" "Uncommitted changes")
          files (harness/state-becomes! page [:tour :cards] #(every? (fn [card] (every? (comp #{harvest-path} :file) (:change card))) %))]
    (check! "a changed page's menu offers it too, and a folder's" (and (offered? changed "Review its changes") (offered? folder "Review its changes"))
            [changed folder])
    (check! "but not an unchanged one's" (and (offered? unchanged "Add to a tour") (not (offered? unchanged "Review its changes"))) unchanged)
    (check! "and it's of that page alone" (seq files) files)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:sky "day" :changes "demo"})
           _ (harness/still! page)]
     (p/do (asked-in-the-pane page)
           (rejected page)
           (asked-in-a-menu page)
           (p/let [errors (harness/errors page)]
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
