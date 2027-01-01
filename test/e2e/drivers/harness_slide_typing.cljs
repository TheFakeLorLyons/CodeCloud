(ns harness-slide-typing
  "Typing on a tour's slides: in what a change proposes, past the lines a
  slide leaves out, and finding and looking up names there."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private tour-path "test/e2e/fixtures/mending.tour.edn")

(def ^:private util-path "src/orchard/util.clj")

(def ^:private core-path "src/orchard/core.clj")

(defn- spot-now [page file-path line column proposed?]
  (p/let [found (dom/evaluate page "([path, line, column, proposed]) => window.codecloudPointOnSlide(path, line, column, proposed)"
                              [file-path line column proposed?])]
    (some-> found js->clj)))

(defn- spot
  "[x y] of a place in the code on the slide, by zero-based line, once it
  stands still. A proposed line counts in the text as the change would leave
  it."
  [page file-path line column & {:keys [proposed?] :or {proposed? false}}]
  (wait/until #(p/let [earlier (spot-now page file-path line column proposed?)
                       _ (wait/pause 200)
                       _ (harness/drawn! page)
                       later (spot-now page file-path line column proposed?)]
                 (when (= earlier later) later))
              8000))

(defn- click! [page [x y]]
  (.click (.-mouse page) x y))

(defn- first-button [page]
  (dom/text page ".card-choices .choice"))

(defn- first-button-becomes! [page label]
  (wait/until #(p/let [shown (first-button page)] (string/includes? (str shown) label)) 5000))

(defn- line-now [page line]
  (harness/state-at page [:buffers util-path :lines line]))

(defn- proposed-text [page]
  (let [names-line 3
        words-line 4]
    (p/let [_ (harness/dispatch! page [:start-tour tour-path])
            _ (wait/until #(dom/visible? page ".overview-title") 5000)
            _ (dom/press! page "ArrowRight")
            _ (first-button-becomes! page "Accept")
            place (spot page util-path words-line 3 :proposed? true)
            _ (click! page place)
            caret (harness/state-becomes! page [:tour :proposed :caret] some?)
            ;; Where the caret is drawn is where its line then stays.
            _ (harness/drawn! page)
            still-open (first-button page)
            _ (dom/type! page "Always ")
            _ (first-button-becomes! page "Next")
            stands (dom/text page ".card-choices .standing")
            typed (line-now page words-line)
            unchanged-above (line-now page names-line)
            [_ y-after] (spot page util-path words-line 3)
            _ (dom/press! page "Control+z")
            _ (dom/press! page "Control+z")
            undone (first-button-becomes! page "Accept")
            put-back (line-now page words-line)]
      (check! "a click puts the caret in a line the change proposes" (= [words-line 3] caret) caret)
      (check! "and changes nothing" (string/includes? (str still-open) "Accept") still-open)
      (check! "typing there makes the change first"
              (= ["Changed" "(defn clamp" "  \"Always Between 0 and 1.\""] [stands unchanged-above typed])
              [stands unchanged-above typed])
      (check! "and the line typed in stays where it was" (< (abs (- y-after (second place))) 2) [place y-after])
      (check! "Ctrl+Z takes back the text, then the change" (and undone (= "  (str/trim (str x)))" put-back)) [undone put-back]))))

(defn- leaving-the-keyboard [page]
  (p/let [_ (dom/press! page "ArrowRight")
          still-here (harness/state-at page [:tour :slide])
          _ (dom/press! page "Escape")
          stopped (harness/state-becomes! page [:editing] nil?)
          _ (dom/press! page "ArrowRight")
          went-on (harness/state-becomes! page [:tour :slide] #(= 2 %))]
    (check! "while typing the arrows move the caret" (= 1 still-here) still-here)
    (check! "Escape gives them back to the slides" (and (nil? stopped) (= 2 went-on)) [stopped went-on])))

(defn- lines-left-out
  "Once rejected, the slide shows a line more than with the change proposed."
  [page]
  (let [last-shown 8
        first-hidden 9
        part [:tour :kept-parts [0 0] :parts 0]]
    (p/let [_ (dom/press! page "ArrowLeft")
            _ (dom/press! page "3")
            place (spot page util-path last-shown 0)
            hidden-before (spot-now page util-path first-hidden 0 false)
            _ (click! page place)
            _ (dom/press! page "ArrowDown")
            shown (spot page util-path first-hidden 0)
            [_ part-end] (harness/state-at page part)
            typed-place (harness/state-at page [:buffers util-path :caret])]
      (check! "lines are left out" (nil? hidden-before) hidden-before)
      (check! "the caret shows them as it comes to them" (and shown (> part-end first-hidden)) [shown part-end])
      (check! "so nothing is typed out of sight" (= first-hidden (first typed-place)) typed-place))))

(defn- finding [page]
  (p/let [_ (dom/press! page "Control+f")
          _ (wait/until #(dom/visible? page ".hud-find") 5000)
          _ (dom/type! page "str/trim")
          boxes (wait/until #(p/let [[shown current :as boxes] (harness/find-boxes page)] (when (and (pos? shown) (= 1 current)) boxes)) 5000)
          _ (dom/press! page "Control+h")
          _ (wait/until #(dom/visible? page ".find-replace-row") 5000)
          ;; Where notices stand on a slide.
          under-pointer (dom/evaluate page "() => {
            const {left, bottom} = document.querySelector('.board-code').getBoundingClientRect();
            const element = document.elementFromPoint(left + 60, bottom - 60);
            return element.closest('.hud-board') ? 'the slide' : element.className;}")
          _ (dom/press! page "Escape")
          _ (dom/press! page "Escape")
          closed (harness/state-becomes! page [:editing] nil?)
          touring (harness/state-at page [:tour :slide])]
    (check! "Ctrl+F finds in the code on the slide" (some? boxes) boxes)
    (check! "with replace open, a click still reaches the code" (= "the slide" under-pointer) under-pointer)
    (check! "Escape closes one thing at a time" (and (nil? closed) (= 1 touring)) [closed touring])))

(defn- looking-up [page]
  (p/let [_ (harness/dispatch! page [:go-to-slide 2])
          ;; util/normalize in grow, on the lines the change leaves alone.
          place (spot page core-path 9 18)
          _ (harness/click-holding! page place ["Control"])
          asides (harness/state-becomes! page [:tour :asides] seq)
          definition (spot page util-path 6 2)
          back (wait/until #(dom/visible? page ".aside-back") 5000)
          _ (dom/click! page ".aside-back")
          gone (harness/state-becomes! page [:tour :asides] empty?)
          own-code (spot page core-path 9 18)]
    (check! "Ctrl and a click show a definition on the slide" (and (= util-path (:file (first asides))) definition) [asides definition])
    (check! "and Back returns to the slide's own code" (and back (empty? gone) own-code) [back gone own-code])))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:sky "day" :data "orchard" :tours tour-path})
           _ (harness/still! page)]
     (p/do (proposed-text page)
           (leaving-the-keyboard page)
           (lines-left-out page)
           (finding page)
           (looking-up page)
           (p/let [errors (harness/errors page)]
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
