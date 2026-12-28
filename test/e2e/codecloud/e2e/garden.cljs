(ns codecloud.e2e.garden
  "A small model for the browser jobs: a post and a step on a wide lawn,
  made by one line of a helper. The post's own line is the harvest's
  fifth."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["path" :as path]
            [clojure.edn :as edn]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def model-file "garden.glb")

(def harvest-path "src/orchard/harvest.clj")

(def boxes
  (let [helper "src/orchard/util.clj:4"
        eighth-line (str harvest-path ":8")]
    [{:name "lawn" :at [0 -0.2 0] :size [60 0.2 60] :color [0.1 0.4 0.1] :made_by [helper eighth-line]}
     {:name "post" :at [0 3 0] :size [2 6 2] :color [0.9 0.1 0.1] :made_by [helper (str harvest-path ":5")]}
     {:name "step" :at [3 0.5 0] :size [2 1 2] :color [0.6 0.5 0.4] :made_by [helper eighth-line]}]))

(defn build!
  "The path of the model the fixtures' maker makes of `boxes`."
  [boxes]
  (let [script (path/join (job/work-directory) "garden.json")
        model (path/join (job/work-directory) "garden.glb")]
    (fs/writeFileSync script (js/JSON.stringify (clj->js boxes)))
    (child-process/execFileSync "node" #js [(path/join (job/root) "test/e2e/fixtures/models/boxes.mjs") "." script model])
    model))

(defn models
  "{:parts {name lit?} :marked-lines}."
  [page]
  (p/let [printed (dom/evaluate page "() => window.codecloudModels()")]
    (edn/read-string printed)))

(defn models-become!
  "Resolves to the last `models` read."
  [page wanted?]
  (p/let [_ (wait/until #(p/let [found (models page)] (wanted? found)) 10000)]
    (models page)))

(defn lit-parts [{:keys [parts]}]
  (into #{} (keep (fn [[part-name lit?]] (when lit? part-name))) parts))

(defn part-point
  "[x y] on the screen, or nil."
  [page part-name]
  (p/let [found (dom/evaluate page "name => window.codecloudPartPoint(name)" part-name)]
    (some-> found js->clj)))

(defn stand!
  "Resolves to where the post is, once the view has taken the model in."
  [page]
  (let [model (build! boxes)]
    (p/let [_ (.route page "**/garden.glb" (fn [route] (.fulfill route #js {:path model})))
            _ (harness/deliver! page {:type :host/views :models [{:file model-file}]})
            _ (wait/until #(part-point page "post") 10000)
            _ (wait/pause 600)
            _ (harness/still! page)]
      (wait/until #(part-point page "post") 10000))))
