(ns harness-models
  "A model among the pages, and the lines that made its parts."
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.garden :as garden]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- point-at! [page [x y]]
  (.move (.-mouse page) x y #js {:steps 5}))

(defn- stands [page]
  (p/let [post (garden/stand! page)
          {:keys [parts]} (garden/models page)
          [_ page-y] (harness/screen-of page "orchard.harvest")]
    (check! "a model the cloud file lists stands in the cloud" (= #{"lawn" "post" "step"} (set (keys parts))) parts)
    (check! "in view, at the feet of the pages" (and post (> (second post) page-y)) {:post post :page-y page-y})
    post))

(def ^:private count-textures
  "() => {
     window.texturesMade = []
     for (const [name, change] of [['createTexture', 1], ['deleteTexture', -1]]) {
       const original = WebGL2RenderingContext.prototype[name]
       WebGL2RenderingContext.prototype[name] = function (...sent) {
         window.texturesMade.push(change)
         return original.apply(this, sent)
       }
     }
   }")

(defn- mirrors-the-hour [page]
  (p/let [turn! (fn [sky] (p/do (harness/dispatch! page [:choose-sky-mode sky])
                                (harness/drawn! page)))
          ;; The first time, much else is made for the night.
          _ (turn! :night)
          _ (turn! :day)
          _ (dom/evaluate page count-textures)
          _ (turn! :night)
          _ (turn! :day)
          changes (p/then (dom/evaluate page "() => window.texturesMade") js->clj)]
    (check! "smooth surfaces get the sky of the hour to mirror, and the last one goes"
            (and (>= (count (filter pos? changes)) 2) (zero? (reduce + changes))) changes)))

(defn- pointed-and-clicked [page post]
  (p/let [_ (point-at! page post)
          lit (garden/models-become! page #(= #{"post"} (garden/lit-parts %)))
          tooltip (wait/until #(p/let [text (dom/text page ".hud-tooltip")] (when (string/includes? (str text) "harvest.clj") text)) 5000)
          _ (.click (.-mouse page) (first post) (second post))
          chosen (harness/state-becomes! page [:chosen-part :name] #(= "post" %))
          marked (garden/models-become! page #(pos? (:marked-lines %)))
          _ (point-at! page [(- (first post) 120) (+ (second post) 120)])
          on-lawn (garden/models-become! page #(pos? (:marked-lines %)))
          _ (.press (.-keyboard page) "Escape")
          let-go (garden/models-become! page #(and (empty? (garden/lit-parts %)) (zero? (:marked-lines %))))]
    (check! "a part lights up under the pointer" (= #{"post"} (garden/lit-parts lit)) lit)
    (check! "and names the line that made it" (string/includes? (str tooltip) "line 5") tooltip)
    (check! "a click chooses it" (= "post" chosen) chosen)
    (check! "and marks the lines that made it" (= 2 (:marked-lines marked)) marked)
    (check! "the ground lights nothing up as the pointer crosses it" (= #{"post"} (garden/lit-parts on-lawn)) on-lawn)
    (check! "Escape lets go of it" (empty? (garden/lit-parts let-go)) let-go)))

(defn- code-comes-to-it [page]
  (p/let [[x y] (garden/part-point page "post")
          _ (.dblclick (.-mouse page) x y)
          focused (harness/state-becomes! page [:focused-id] #(= "orchard.harvest" %))
          ready (wait/until #(p/let [found (dom/evaluate page "id => window.codecloudReadyToPointInto(id)" "orchard.harvest")] found) 20000)
          [center-x _ half-width] (harness/screen-of page "orchard.harvest")
          still-there (garden/part-point page "post")
          ;; Counted from zero.
          line-8 (harness/point-of page "orchard.harvest" garden/harvest-path 7 3)
          _ (point-at! page line-8)
          by-line (garden/models-become! page #(= #{"lawn" "step" "post"} (garden/lit-parts %)))]
    (check! "a double click brings the page that made it" (and ready (= "orchard.harvest" focused)) focused)
    (check! "beside the part, which stays in view" (and still-there (> (abs (- center-x (first still-there))) half-width))
            {:page [center-x half-width] :part still-there})
    (check! "a line lights up what it made, beside the part chosen" (= #{"lawn" "step" "post"} (garden/lit-parts by-line)) by-line)))

(defn- comes-and-goes [page]
  (p/let [_ (harness/dispatch! page [:click-empty])
          _ (harness/dispatch! page [:click-empty])
          _ (harness/dispatch! page [:frame-all])
          _ (harness/still! page)
          _ (harness/dispatch! page [:toggle-window-shown "window-1"])
          hidden (wait/until #(p/let [found (garden/part-point page "post")] (nil? found)) 5000)
          _ (harness/dispatch! page [:toggle-window-shown "window-1"])
          shown (wait/until #(garden/part-point page "post") 10000)
          _ (garden/build! (subvec garden/boxes 0 2))
          _ (harness/dispatch! page [:reload-window "window-1"])
          rebuilt (garden/models-become! page #(= 2 (count (:parts %))))
          _ (harness/deliver! page {:type :host/views :models []})
          gone (garden/models-become! page #(empty? (:parts %)))]
    (check! "a hidden model leaves the cloud" hidden)
    (check! "and comes back" (some? shown))
    (check! "one built again takes the place of the last" (= #{"lawn" "post"} (set (keys (:parts rebuilt)))) rebuilt)
    (check! "and one the cloud file no longer lists goes" (empty? (:parts gone)) gone)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "day"})
           _ (harness/still! page)
           post (stands page)
           _ (pointed-and-clicked page post)
           _ (code-comes-to-it page)
           _ (mirrors-the-hour page)
           _ (comes-and-goes page)
           errors (harness/errors page)]
     (check! "no script error along the way" (empty? errors) errors)
     (harness/close! page))))
