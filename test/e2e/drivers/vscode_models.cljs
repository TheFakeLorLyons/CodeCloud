(ns vscode-models
  "Models that programs keep current in a real editor: a small one written
  for Node, and Blender where it is installed."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private garden-cloud
  "{:models [{:file \"garden.json\" :run [\"node\" \"tools/boxes.mjs\"]}]}\n")

(def ^:private red "[0.9, 0.02, 0.02]")
(def ^:private green "[0.02, 0.5, 0.02]")

(defn- colors
  "Shares of the cloud that are red and green, below its toolbar."
  [page frame]
  (p/let [{:keys [x y width height]} (dom/box frame "canvas")
          toolbar-height 80]
    (pixels/stats page {:x x :y (+ y toolbar-height) :width width :height (- height toolbar-height)})))

(defn- colors-become!
  "Resolves to the shares, or nil."
  [page frame wanted?]
  (wait/until #(p/let [found (colors page frame)] (when (wanted? found) found)) 60000 500))

(defn- allow! [page]
  (p/let [asked (wait/until #(p/let [found (vscode/notifications page)]
                               (some (fn [text] (when (string/includes? text "Run it now") text)) found))
                            30000)
          _ (when asked (.click (.first (.locator page ".notification-list-item .monaco-button" #js {:hasText "Run It"}))))]
    asked))

(defn- notice-becomes! [frame wanted]
  (wait/until #(p/let [found (dom/texts frame ".hud-notices .notice span")]
                 (some (fn [text] (when (string/includes? text wanted) text)) found))
              20000))

(defn- asks-only-for-another-program!
  "Reloads the window, and then has the cloud file name other arguments."
  [page folder]
  (p/let [_ (vscode/run-command! page "Developer: Reload Window")
          _ (wait/pause 4000)
          frame (vscode/enter-cloud! page)
          standing (wait/until #(p/let [{:keys [greenish]} (colors page frame)] (when (> greenish 0.002) greenish)) 30000 500)
          told (vscode/notifications page)
          _ (fixtures/write! folder "codecloud.cld" (string/replace garden-cloud "boxes.mjs\"" "boxes.mjs\" \"--again\""))
          asked (allow! page)]
    (check! "after a reload the model stands again without another question"
            (and standing (not-any? #(string/includes? % "Run it now") told)) [standing told])
    (check! "other arguments are asked about" (string/includes? (str asked) "--again") asked)))

(defn- garden [page frame folder]
  (p/let [before (colors page frame)
          asked (allow! page)
          standing (colors-become! page frame #(> (:reddish %) (+ (:reddish before) 0.002)))
          written (fixtures/read-text folder "garden.json")
          _ (fixtures/write! folder "garden.json" (string/replace written red green))
          changed (colors-become! page frame #(and (> (:greenish %) (+ (:greenish before) 0.002))
                                                   (< (:reddish %) (+ (:reddish before) 0.001))))
          _ (fixtures/write! folder "garden.json" "[{")
          problem (notice-becomes! frame "garden.json: ")
          kept (colors page frame)]
    (check! "the program a cloud file names is run once the viewer allows it" (string/includes? (str asked) "node tools/boxes.mjs") asked)
    (check! "its model stands in the cloud" (some? standing) [before standing])
    (check! "and changes when its file is saved" (some? changed) changed)
    (check! "what the program says went wrong is told" (some? problem) problem)
    (check! "while the last model stays" (> (:greenish kept) (+ (:greenish before) 0.002)) kept)
    (fixtures/write! folder "garden.json" (string/replace written red green))
    (asks-only-for-another-program! page folder)))

(defn- blender-installed? []
  (zero? (or (.-status (child-process/spawnSync "blender" #js ["--version"] #js {:stdio "ignore"})) 1)))

(defn- made-by
  "{name [place]} of the things in a model that Blender wrote."
  [model]
  (let [^js written (fs/readFileSync model)
        length-at 12
        words-at 20
        words (.toString written "utf8" words-at (+ words-at (.readUInt32LE written length-at)))]
    (into {} (map (juxt :name (comp :made_by :extras))) (:nodes (js->clj (js/JSON.parse words) :keywordize-keys true)))))

(defn- names-its-lines []
  (let [folder (path/join (job/root) "test/e2e/fixtures/models")
        model (path/join (job/work-directory) "lines.glb")
        _ (child-process/spawnSync "blender" #js ["--background" "--python" (path/join (job/root) "runners/blender.py")
                                                  "--" folder (path/join folder "lines.py") model]
                                   #js {:input ""})
        lines (string/split-lines (fixtures/read-text folder "lines.py"))
        found (made-by model)
        line-of (fn [place] (get lines (dec (js/parseInt (second (string/split place #":"))))))]
    (check! "each thing names the line that made it, however much ran before"
            (and (= 3 (count found))
                 (every? (fn [[thing-name places]] (some #(string/includes? (line-of %) thing-name) places)) found))
            found)))

(defn- ends-by-itself []
  (let [folder (path/join (job/work-directory) "ending")
        ends-with (fn [exit-value]
                    (let [script (path/join folder (str "exit-" exit-value ".py"))
                          model (path/join folder (str "exit-" exit-value ".glb"))]
                      (fs/mkdirSync folder #js {:recursive true})
                      (fs/writeFileSync script (str "import sys\nimport bpy\nbpy.ops.mesh.primitive_cube_add()\nsys.exit(" exit-value ")\n"))
                      (child-process/spawnSync "blender" #js ["--background" "--python" (path/join (job/root) "runners/blender.py")
                                                              "--" folder script model]
                                               #js {:input ""})
                      (fs/existsSync model)))
        built (into {} (map (juxt identity ends-with)) ["None" "0" "3"])]
    (check! "a script that ends itself has a model unless it ends with an error" (= {"None" true "0" true "3" false} built) built)))

(defn- lighthouse []
  (p/let [project (fixtures/copy! "test/e2e/fixtures/demo" "with-lighthouse")
          folder (path/join project "lighthouse-scene")
          {:keys [page] :as editor} (vscode/launch! project {"files.simpleDialog.enable" true})
          _ (wait/until #(string/includes? (vscode/extension-log editor) "CodeCloud is ready") 30000)
          _ (vscode/run-command! page "CodeCloud: Open the Lighthouse Example")
          _ (vscode/quick-input-asking! page "Put the Lighthouse Here")
          _ (wait/pause 500)
          _ (.press (.-keyboard page) "Enter")
          copied (wait/until #(fs/existsSync (path/join folder "codecloud.cld")) 15000)
          frame (vscode/cloud-frame page 30000)
          _ (allow! page)
          ;; The stripes cover three pixels in a thousand.
          red? (fn [{:keys [reddish greenish]}] (> reddish (+ greenish 0.001)))
          green? (fn [{:keys [reddish greenish]}] (> greenish (+ reddish 0.001)))
          standing (colors-become! page frame red?)
          written (fixtures/read-text folder "tower.py")
          _ (fixtures/write! folder "stripes.json" "[0.6, 0.6, 0.6]")
          ;; Says when it has read the data, and then takes its time.
          _ (fixtures/write! folder "tower.py" (string/replace written "RED, WHITE, GOLD, SLATE = (0.6, 0.04, 0.03), "
                                                               (str "import json, time\n"
                                                                    "RED = json.load(open(__file__.replace('tower.py', 'stripes.json')))\n"
                                                                    "open(__file__.replace('tower.py', 'read.txt'), 'w').close()\n"
                                                                    "time.sleep(4)\n"
                                                                    "WHITE, GOLD, SLATE = ")))
          building-again (wait/until #(fs/existsSync (path/join folder "read.txt")) 30000)
          _ (fixtures/write! folder "stripes.json" "[0.04, 0.5, 0.03]")
          green (colors-become! page frame green?)
          _ (fixtures/write! folder "stripes.json" "[0.6, 0.04, 0.03]")
          red-again (colors-become! page frame red?)
          _ (fixtures/write! folder "tower.py" (string/replace written "painted(drum(" "painted(drums("))
          problem (notice-becomes! frame "tower.py")]
    (check! "Open the Lighthouse Example puts a copy in the folder chosen, and opens its cloud" (and copied (some? frame)))
    (check! "Blender builds the lighthouse in the cloud" (some? standing))
    (check! "and builds it again when a file it reads is saved" building-again)
    (check! "or data that its code opens, even while the first build that reads it runs" (some? green))
    (check! "and at later saves of that data" (some? red-again))
    (check! "a mistake is told with its file and line" (string/includes? (str problem) "tower.py, line 13") problem)))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           _ (fixtures/write! folder "codecloud.cld" garden-cloud)
           _ (fixtures/write! folder "garden.json" (fixtures/read-text (job/root) "test/e2e/fixtures/models/garden.json"))
           _ (fixtures/write! folder "tools/boxes.mjs" (fixtures/read-text (job/root) "test/e2e/fixtures/models/boxes.mjs"))
           {:keys [page]} (vscode/launch! folder)
           frame (vscode/enter-cloud! page)
           _ (garden page frame folder)]
     (if (blender-installed?)
       (do (names-its-lines)
           (ends-by-itself)
           (lighthouse))
       (println "Blender isn't installed, so the lighthouse is left out.")))))
