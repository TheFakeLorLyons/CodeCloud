(ns harness-graphics-card
  "The machine's own graphics card draws what software does. Without one
  that Chromium can use there is nothing to compare."
  (:require ["path" :as path]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.garden :as garden]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.prepare :as prepare]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private scenes
  "What puts each on screen, one after the other."
  [["a model with its shadow among the pages" [:frame-all]]
   ["one page by itself" [:double-click-namespace "orchard.harvest"]]
   ["a page lifted" [:click-namespace "orchard.harvest"]]])

(defn- drawn-with
  "{scene blocks}. Nothing moves in the simple sky."
  [gpu-switches label]
  (p/let [side 40
          chromium (browser/launch! gpu-switches)
          page (harness/open! chromium {:data "orchard" :sky "simple"})
          _ (harness/still! page)
          _ (garden/stand! page)
          pictures (reduce (fn [taken [scene event]]
                             (p/let [pictures taken
                                     _ (harness/dispatch! page event)
                                     _ (wait/pause 500)
                                     _ (harness/still! page)
                                     _ (wait/pause 1000)
                                     _ (.screenshot page #js {:path (path/join (job/shots-directory) (str "graphics-card-" label "-" (count pictures) ".png"))})
                                     blocks (pixels/blocks page side)]
                               (assoc pictures scene blocks)))
                           (p/resolved {})
                           scenes)
          errors (harness/errors page)]
    (check! (str "no script error drawing with " label) (empty? errors) errors)
    (harness/close! page)
    pictures))

(defn- strayed
  "{block [software card]} of those whose color differs."
  [in-software with-card]
  (let [most-apart 24]
    (into {}
          (keep (fn [[block color]]
                  (let [other (get with-card block)]
                    (when (some #(> % most-apart) (map (comp abs -) color other)) [block [color other]]))))
          in-software)))

(check/run!
 (fn []
   (p/let [{:keys [switches renderer]} (prepare/gpu)]
     (if (nil? switches)
       (check! "no graphics card answers Chromium, so there is nothing to compare" true)
       (p/let [_ (println (str "Drawing with " renderer))
               [in-software with-card] (p/all [(drawn-with nil "software") (drawn-with switches "card")])]
         (doseq [[scene] scenes
                 :let [differing (strayed (get in-software scene) (get with-card scene))]]
           (check! (str "the card draws " scene " as software does") (empty? differing) differing)))))))
