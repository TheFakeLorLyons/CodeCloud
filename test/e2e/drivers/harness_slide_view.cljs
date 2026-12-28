(ns harness-slide-view
  "A view of the cloud on a tour's slides."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.garden :as garden]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private tour
  {:title "The garden"
   :cards [{:title "The post" :view {:model garden/model-file :show ["post"] :light ["post"]}
            :code [{:file garden/harvest-path :light [[5 5]]}] :say "Lit, and its line below it."}
           {:title "The harvest" :view {:file garden/harvest-path} :say "With what it is tied to."}
           {:title "A misspelled part" :view {:model garden/model-file :show ["pots"]} :say "All of it instead."}
           {:title "What isn't there" :view {:model "gone.glb"} :say "Its words stay."}
           {:title "Only words" :say "Nothing else."}]})

(defn- slide-becomes! [page slide]
  (harness/state-becomes! page [:tour :slide] #(= slide %)))

(defn- step! [page slide]
  (p/do (dom/press! page "ArrowRight") (slide-becomes! page slide)))

(defn- view-on-slide [page]
  (harness/view-of page true))

(defn- rests!
  "Resolves to the slide's view once two frames in a row have the same."
  [page]
  (p/loop [before nil]
    (p/let [_ (harness/drawn! page)
            now (view-on-slide page)]
      (if (= before now) now (p/recur now)))))

(defn- near? [[& numbers] [& others]]
  (every? #(< (abs %) 0.5) (map - numbers others)))

(defn- of-a-model [page]
  (p/let [_ (harness/deliver! page {:type :host/tour :path "test/garden.tour.edn" :tour tour})
          _ (wait/until #(dom/visible? page ".board-overview") 5000)
          _ (step! page 1)
          lit (garden/models-become! page #(= #{"post"} (garden/lit-parts %)))
          view-box (dom/box page ".board-view")
          code-box (dom/box page ".board-code")
          words (dom/attribute page ".board-view" "aria-label")
          view (rests! page)
          _ (step! page 2)
          later (garden/models-become! page #(empty? (garden/lit-parts %)))]
    (check! "a slide shows a part of a model in the cloud, lit" (= #{"post"} (garden/lit-parts lit)) lit)
    (check! "above its code" (and view-box (<= (+ (:y view-box) (:height view-box)) (:y code-box))) [view-box code-box])
    (check! "and says so to those who can't see it" (string/includes? words "post") words)
    (check! "until the next slide" (empty? (garden/lit-parts later)) later)
    view))

(defn- of-a-page [page view-before]
  (p/let [view (rests! page)
          names (wait/until #(p/let [names (dom/texts page ".board-view .cloud-label")] (when (some #{"util"} names) names)) 10000)
          full-height (dom/box page ".board-view")
          card (dom/box page ".board-card")]
    (check! "the next one goes to a page and what it is tied to" (and names (not (near? view-before view))) [names view])
    (check! "as tall as the card without code" (< (abs (- (:height full-height) (:height card))) 10) [full-height card])))

(defn- turning [page]
  (p/let [[_ _ _ distance azimuth] (rests! page)
          view-box (dom/box page ".board-view")
          [middle-x middle-y] (dom/center view-box)
          mouse (.-mouse page)
          _ (.move mouse middle-x middle-y)
          _ (.down mouse)
          _ (.move mouse (+ middle-x 120) middle-y #js {:steps 6})
          _ (.up mouse)
          _ (.wheel mouse 0 600)
          _ (wait/until #(p/let [[_ _ _ farther] (view-on-slide page)] (not= farther distance)) 5000)
          [_ _ _ farther turned] (rests! page)
          _ (.dblclick mouse middle-x middle-y)
          _ (wait/until #(p/let [[_ _ _ again] (view-on-slide page)] (not= again farther)) 5000)
          [_ _ _ again] (rests! page)]
    (check! "a drag turns the view, and the wheel moves it away" (and (> farther (* 2 distance)) (> (abs (- turned azimuth)) 0.3))
            [distance farther azimuth turned])
    (check! "a double click brings back what the slide shows" (< again (* 0.8 farther)) [distance farther again])))

(defn- missing [page]
  (p/let [_ (step! page 3)
          misspelled (dom/text-becomes! page ".view-note" "pots")
          _ (step! page 4)
          gone (dom/text-becomes! page ".view-note" "gone.glb")
          button (dom/visible? page ".view-in-cloud")
          labels (dom/visible? page ".board-view .cloud-label")
          _ (step! page 5)
          view-half (dom/visible? page ".board-view")]
    (check! "a part that isn't there is told of" misspelled)
    (check! "as is a model, with nothing else in its place" (and gone (not button) (not labels)) [gone button labels])
    (check! "a slide without a view has no room for one" (not view-half))))

(defn- into-the-cloud [page view-of-cloud]
  (p/let [_ (dom/click! page ".board-card .board-leave")
          _ (harness/state-becomes! page [:tour] nil?)
          _ (harness/drawn! page)
          as-left (harness/view-of page false)
          _ (.route page "**/test/garden.tour.edn" (fn [^js route] (.fulfill route #js {:body (pr-str tour)})))
          _ (harness/deliver! page {:type :host/tour :path "test/garden.tour.edn" :tour tour :anew? true})
          _ (slide-becomes! page 0)
          _ (step! page 1)
          _ (garden/models-become! page #(= #{"post"} (garden/lit-parts %)))
          on-slide (rests! page)
          _ (dom/click! page ".view-in-cloud")
          _ (harness/state-becomes! page [:tour] nil?)
          _ (harness/drawn! page)
          in-cloud (harness/view-of page false)
          chosen (harness/state-at page [:chosen-part :name])
          _ (dom/press! page "Alt+ArrowLeft")
          returned (slide-becomes! page 1)]
    (check! "the cloud stands as it was before the tour" (near? view-of-cloud as-left) [view-of-cloud as-left])
    (check! "the button goes to the same view in the cloud" (near? on-slide in-cloud) [on-slide in-cloud])
    (check! "where the part stays lit" (= "post" chosen) chosen)
    (check! "and Alt+Left goes back to the slide" (= 1 returned) returned)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "simple"})
           _ (harness/still! page)
           _ (garden/stand! page)
           view-of-cloud (harness/view-of page false)
           view-of-post (of-a-model page)]
     (p/do (of-a-page page view-of-post)
           (turning page)
           (missing page)
           (into-the-cloud page view-of-cloud)
           (p/let [errors (harness/errors page)]
             (check! "no script errors" (empty? errors) errors))
           (harness/close! page)))))
