(ns vscode-settings
  "VS Code's settings reaching the open cloud, and the Ignored list."
  (:require ["fs" :as fs]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- sky-label [frame]
  (dom/attribute frame ".sky-button" "aria-label"))

(defn- sky-region
  "A stretch of bare sky near the canvas's left edge, below the toolbar."
  [frame]
  (p/let [{:keys [x y height]} (dom/box frame "canvas")]
    {:x (+ x 20) :y (+ y (* height 0.55)) :width 60 :height 60}))

(defn- environment [editor frame]
  (p/let [before (sky-label frame)
          _ (vscode/write-settings! editor {"codecloud.sky" "night"})
          after (wait/until #(p/let [label (sky-label frame)] (when (string/includes? (str label) "Night") label)) 15000)]
    (check! "the cloud opens in the Simple environment" (string/includes? (str before) "Simple") before)
    (check! "codecloud.sky changes the environment of the open cloud" (some? after) after)))

(defn- simple-color
  "Simple lightens the color it is given, so the check wants green to
  lead, well away from the theme's color."
  [editor frame]
  (p/let [_ (vscode/write-settings! editor {"codecloud.sky" "simple"})
          _ (wait/until #(p/let [label (sky-label frame)] (string/includes? (str label) "Simple")) 15000)
          region (sky-region frame)
          _ (wait/pause 1000)
          {[_ green-before _] :mean} (pixels/stats (.page frame) region)
          _ (vscode/write-settings! editor {"codecloud.sky" "simple" "codecloud.simpleColor" "#1f6f4a"})
          colored (wait/until #(p/let [{[red green blue] :mean} (pixels/stats (.page frame) region)]
                                 (when (and (> green (+ red 20)) (> green (+ blue 10)) (> (js/Math.abs (- green green-before)) 30))
                                   [red green blue]))
                              15000)
          seen (pixels/stats (.page frame) region)]
    (check! "codecloud.simpleColor paints the Simple environment" (some? colored)
            {:green-before green-before :after (:mean seen)})))

(defn- toolbar-colors [editor frame]
  (p/let [colored (dom/has-class? frame ".hud-toolbar" "is-colored")
          _ (vscode/write-settings! editor {"codecloud.toolbarColors" "plain"})
          plain (wait/until #(p/let [still (dom/has-class? frame ".hud-toolbar" "is-colored")] (not still)) 15000)]
    (check! "the toolbar's icons start in their colors" colored)
    (check! "codecloud.toolbarColors plain draws them in the text color" plain)))

(defn- spaces [editor frame]
  (p/let [_ (vscode/write-settings! editor {"codecloud.spaces" [{"name" "Greenhouse" "light" "day" "layout" "room"}]})
          listed (wait/until #(p/let [found (dom/texts frame ".sky-menu-list")]
                                (some (fn [text] (when (string/includes? text "Greenhouse") text)) found))
                             15000)]
    (check! "a space described in codecloud.spaces joins the environments" (some? listed) listed)))

(defn- chosen-in-cloud [editor frame]
  (p/let [_ (vscode/write-settings! editor {})
          _ (wait/until #(p/let [label (sky-label frame)] (string/includes? (str label) "Simple")) 15000)
          _ (dom/click! frame ".sky-button")
          saved (wait/until #(let [text (str (fs/readFileSync (:settings-file editor) "utf8"))]
                               (second (re-find #"\"codecloud\.sky\"\s*:\s*\"([^\"]+)\"" text)))
                            15000)]
    (check! "an environment chosen in the cloud is saved to the settings" (and saved (not= "simple" saved)) saved)))

(defn- ignored [frame]
  (p/let [_ (dom/click! frame ".views-button")
          _ (wait/until #(dom/visible? frame ".hud-views") 10000)
          _ (dom/click! frame ".ignored-heading")
          listed (wait/until #(p/let [found (dom/texts frame ".ignored-list li")]
                                (when (some (fn [text] (string/includes? text "build")) found) found))
                             15000)]
    (check! "a folder the .gitignore names is listed under Ignored" (some? listed) listed)))

(check/run!
 (fn []
   (p/let [folder (let [target (fixtures/copy! "test/e2e/fixtures/demo")]
                    (fixtures/write! target ".gitignore" "build/\n")
                    (fixtures/write! target "build/generated.cljc" "(ns build.generated)\n")
                    (fixtures/commit! target "an ignored folder")
                    target)
           editor (vscode/launch! folder)
           page (:page editor)
           frame (vscode/enter-cloud! page)]
     (p/do (environment editor frame)
           (simple-color editor frame)
           (toolbar-colors editor frame)
           (spaces editor frame)
           (chosen-in-cloud editor frame)
           (ignored frame)))))
