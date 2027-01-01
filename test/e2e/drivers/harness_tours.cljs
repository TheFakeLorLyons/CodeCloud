(ns harness-tours
  "A tour on the whiteboard: its slides, the divider, mistakes, other
  tours, an invitation, and the ways between slides and the cloud."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private orchard-path "test/orchard.tour.edn")

(def ^:private example-path "tours/how-codecloud-works.tour.edn")

(def ^:private orchard-tour
  {:title "The orchard"
   :cards [{:title "Two parts of one file"
            :code [{:file "src/orchard/util.clj" :show ['clamp 'slug] :light ["defn slug"]}]
            :say "The rest is **left out**."}
           {:title "All of it"
            :code [{:file "src/orchard/util.clj"} {:file "src/orchard/core.clj"} {:file "src/orchard/harvest.clj"}
                   {:file "src/orchard/util.clj"} {:file "src/orchard/core.clj"} {:file "src/orchard/gone.clj"}]
            :say "Too much to fit."}
           {:title "Only words" :say "No code here."}]})

(defn- give! [page message]
  (harness/deliver! page (merge {:type :host/tour :path orchard-path :tour orchard-tour} message)))

(defn- slide-becomes! [page slide]
  (harness/state-becomes! page [:tour :slide] #(= slide %)))

(defn- area-of [page selector]
  (dom/box page selector))

(defn- drawn-spread
  "How much what is drawn in an area varies, zero for a bare board."
  [page selector]
  (p/let [area (area-of page selector)
          {:keys [spread]} (pixels/stats page area)]
    spread))

(defn- drawn? [page selector]
  (let [bare-spread 0.01]
    (wait/until #(p/let [spread (drawn-spread page selector)] (> spread bare-spread)) 15000)))

(defn- coming [page]
  (p/let [before (dom/visible? page ".hud-toolbar")
          camera-before (harness/screen-of page "orchard.core")
          _ (give! page {})
          _ (wait/until #(dom/visible? page ".board-overview") 5000)
          titles (dom/texts page ".slide-title")
          pictured (drawn? page ".slide-picture")
          words (dom/text page ".slide-words")
          toolbar (dom/visible? page ".hud-toolbar")]
    (check! "a tour opens on a slide that shows all the others"
            (= ["1Two parts of one file" "2All of it" "3Only words"] titles) titles)
    (check! "with their code, small" pictured)
    (check! "or their words, when they have no code" (= "No code here." words) words)
    (check! "the cloud and its tools are hidden" (and before (not toolbar)) [before toolbar])
    camera-before))

(defn- walking [page]
  (p/let [_ (dom/press! page "ArrowRight")
          _ (slide-becomes! page 1)
          code (drawn? page ".board-code")
          title (dom/text page ".board-card .card-title")
          bold (dom/text page ".card-text strong")
          number (dom/text page ".card-number")
          _ (dom/press! page "ArrowRight")
          _ (slide-becomes! page 2)
          longer (wait/until #(dom/has-class? page ".board-code" "has-more-below") 5000)
          note (dom/text page ".board-note")
          {:keys [x y width height]} (area-of page ".board-code")
          _ (.move (.-mouse page) (+ x (/ width 2)) (+ y (/ height 2)))
          _ (.wheel (.-mouse page) 0 200)
          scrolled (wait/until #(dom/has-class? page ".board-code" "has-more-above") 5000)
          _ (dom/press! page "ArrowRight")
          _ (dom/press! page "ArrowRight")
          last-slide (slide-becomes! page 3)
          code-half (dom/visible? page ".board-code")
          _ (dom/press! page "Home")
          first-slide (slide-becomes! page 0)
          _ (dom/click! page ".small-slide:nth-child(2) .slide-open")
          chosen (slide-becomes! page 2)
          _ (dom/press! page "ArrowLeft")
          back (slide-becomes! page 1)]
    (check! "Right goes to the first slide, its code drawn on the board" code)
    (check! "and its card beside it" (= ["Two parts of one file" "left out" "1 / 3"] [title bold number]) [title bold number])
    (check! "code too long for the board scrolls" (and longer scrolled) [longer scrolled])
    (check! "a file that is gone is named" (string/includes? (str note) "src/orchard/gone.clj isn't there") note)
    (check! "Right stops at the last slide, and words alone have the board to themselves"
            (and (= 3 last-slide) (not code-half)) [last-slide code-half])
    (check! "Home goes back to the first, where a click goes to a slide, and Left goes back one"
            (= [0 2 1] [first-slide chosen back]) [first-slide chosen back])))

(defn- resizing [page]
  (p/let [before (area-of page ".board-code")
          {:keys [x y width height]} (area-of page ".board-divider")
          ^js mouse (.-mouse page)
          _ (.move mouse (+ x (/ width 2)) (+ y (/ height 3)))
          _ (.down mouse)
          _ (.move mouse (+ x 200) (+ y (/ height 3)) #js {:steps 5})
          dragging (area-of page ".board-code")
          _ (.up mouse)
          share (harness/state-becomes! page [:board-split] #(> % 0.6))
          remembered (harness/sent page)
          dropped (area-of page ".board-code")
          _ (.dblclick mouse (+ x 200) (+ y (/ height 3)))
          evened (harness/state-becomes! page [:board-split] #(= 0.5 %))]
    (check! "dragging the divider gives the code more room, at once"
            (> (:width dragging) (+ 150 (:width before))) [(:width before) (:width dragging)])
    (check! "letting go keeps it, and the choice is remembered"
            (and (> share 0.6) (< (js/Math.abs (- (:width dropped) (:width dragging))) 2)
                 (some #{:view/save-preference} remembered))
            [share dropped remembered])
    (check! "a double-click evens the halves" (= 0.5 evened) evened)))

(defn- mistaken [page]
  (p/let [_ (give! page {:tour nil :problems [{:line 7 :message "This card needs a :title in quotes."}]})
          problem (wait/until #(dom/text page ".board-problem li") 5000)
          title (dom/text page ".board-card .card-title")
          _ (dom/click! page ".board-problem .action-button")
          _ (wait/until #(p/let [sent (harness/sent page)] (some #{:view/open-beside} sent)) 5000)
          sent (harness/sent page)
          _ (give! page {:tour (assoc-in orchard-tour [:cards 0 :title] "Mended")})
          mended (wait/until #(p/let [text (dom/text page ".board-card .card-title")] (when (= "Mended" text) text)) 5000)
          still-told (dom/visible? page ".board-problem")]
    (check! "a mistake in the file is told with its line, and the slide stays"
            (and (= "Line 7: This card needs a :title in quotes." problem) (= "Two parts of one file" title)) [problem title])
    (check! "from there the file opens" (some #{:view/open-beside} sent) sent)
    (check! "once mended, the slide shows the change" (and mended (not still-told)) [mended still-told])))

(defn- other-tours [page]
  (p/let [_ (harness/deliver! page {:type :host/tours :paths [orchard-path example-path]})
          _ (dom/press! page "ArrowDown")
          other (harness/state-becomes! page [:tour :title] #(= "How CodeCloud works" %))
          number (dom/text page ".tour-number")]
    (check! "Down goes to the next tour" (= ["How CodeCloud works" "Tour 2 of 2"] [other number]) [other number])))

(defn- leaving [page place-before]
  (p/let [_ (dom/press! page "Escape")
          _ (wait/until #(p/let [open? (dom/has-class? page ".hud-board" "is-open")] (not open?)) 5000)
          toolbar (dom/visible? page ".hud-toolbar")
          place (harness/screen-of page "orchard.core")
          sent (harness/sent page)]
    (check! "Escape leaves for the cloud, as it was"
            (and toolbar (every? #(< (js/Math.abs %) 2) (map - place place-before))) [toolbar place-before place])
    (check! "and the host stops following the file" (some #{:view/close-tour} sent) sent)))

(defn- invited [page]
  (p/let [_ (harness/deliver! page {:type :host/tour-invitation :path example-path :title "How CodeCloud works" :slide-count 7})
          notice (wait/until #(dom/text page ".tour-invitation span") 5000)
          touring (harness/state-at page [:tour])
          _ (dom/click-text! page ".tour-invitation button" "Later")
          waiting (wait/until #(p/let [text (dom/text page ".tours-waiting")] (when (= "1" text) text)) 5000)
          _ (dom/click! page ".tours-button")
          _ (wait/until #(dom/visible? page ".hud-tours") 5000)
          names (dom/texts page ".hud-tours .tour-name")
          marked (dom/text page ".hud-tours .tour-new")
          _ (dom/click-text! page ".hud-tours .tour-start" "how-codecloud-works")
          started (harness/state-becomes! page [:tour :title] some?)
          taken-up (harness/state-at page [:tours :invitation])]
    (check! "a new tour invites, and doesn't start by itself"
            (and (= "A tour for you: How CodeCloud works, 7 slides" notice) (nil? touring)) [notice touring])
    (check! "put off, it waits in the Tours pane"
            (and waiting (= ["orchard" "how-codecloud-works"] names) (= "New" marked)) [waiting names marked])
    (check! "a click there starts it" (and (= "How CodeCloud works" started) (nil? taken-up)) [started taken-up])))

(defn- press-side-button!
  "The mouse's \"back\" or \"forward\", which Playwright has no name for."
  [page button]
  (p/let [^js session (.newCDPSession (.context page) page)
          press! (fn [kind] (.send session "Input.dispatchMouseEvent"
                                   #js {:type kind :button button :x 300 :y 300 :clickCount 1}))]
    (p/do (press! "mousePressed") (press! "mouseReleased") (.detach session))))

(defn- stepping-back [page]
  (p/let [_ (give! page {})
          resumed (harness/state-becomes! page [:tour :slide] some?)
          _ (dom/press! page "Home")
          _ (slide-becomes! page 0)
          _ (dom/press! page "ArrowRight")
          _ (dom/press! page "ArrowRight")
          _ (slide-becomes! page 2)
          _ (press-side-button! page "back")
          back (slide-becomes! page 1)
          _ (press-side-button! page "forward")
          forward (slide-becomes! page 2)
          _ (dom/press! page "Alt+ArrowLeft")
          by-key (slide-becomes! page 1)]
    (check! "a tour goes on at the slide where it was left" (= 1 resumed) resumed)
    (check! "the mouse's back and forward buttons go from slide to slide, as Alt+Left does"
            (= [1 2 1] [back forward by-key]) [back forward by-key])))

(defn- to-the-cloud [page]
  (p/let [_ (.route page (str "**/" orchard-path) (fn [^js route] (.fulfill route #js {:body (pr-str orchard-tour)})))
          _ (drawn? page ".board-code")
          _ (dom/click! page ".slide-file")
          _ (harness/state-becomes! page [:tour] nil?)
          close? (wait/until #(p/let [flying? (harness/flying? page)
                                      place (harness/screen-of page "orchard.util")]
                                (and (not flying?) (harness/near-center? place)))
                             harness/glide-patience)
          back-to (dom/text page ".trail-back .trail-name")
          _ (dom/click! page ".trail-back")
          again (slide-becomes! page 1)]
    (check! "the button at a file's name goes to its page in the cloud" close?)
    (check! "from where back is the slide" (= ["Slide 1" 1] [back-to again]) [back-to again])))

(defn- by-the-menu [page]
  (p/let [_ (drawn? page ".board-code")
          {:keys [x y height]} (dom/box page ".slide-file")
          right-click! #(.click (.-mouse page) (- x 100) (+ y height 50) #js {:button "right"})
          _ (right-click!)
          _ (wait/until #(dom/visible? page ".hud-menu.is-open") 5000)
          items (dom/texts page ".hud-menu.is-open .menu-item")
          _ (dom/press! page "Escape")
          _ (harness/state-becomes! page [:menu] nil?)
          still-there (harness/state-at page [:tour :slide])
          _ (right-click!)
          _ (wait/until #(dom/visible? page ".hud-menu.is-open") 5000)
          _ (dom/click-text! page ".hud-menu.is-open .menu-item" "Bring it closer")
          lifted (harness/state-becomes! page [:focused-id] some?)
          touring (harness/state-at page [:tour])]
    (check! "a right-click on a slide's code has the page's menu, with the way to the cloud first"
            (and (= "Go to it in the cloud" (first items)) (some #{"Open in the editor"} items) (some #{"Pin to the grid"} items))
            items)
    (check! "Escape closes only the menu" (= 1 still-there) still-there)
    (check! "what needs the cloud leaves the tour for the page" (and (= "orchard.util" lifted) (nil? touring)) [lifted touring])))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:sky "day"})
           _ (harness/still! page)
           place-before (coming page)]
     (p/do (walking page)
           (resizing page)
           (mistaken page)
           (other-tours page)
           (leaving page place-before)
           (invited page)
           (stepping-back page)
           (to-the-cloud page)
           (by-the-menu page)
           (p/let [errors (harness/errors page)]
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
