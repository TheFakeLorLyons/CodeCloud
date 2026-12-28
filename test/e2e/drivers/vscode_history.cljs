(ns vscode-history
  "Stepping through real commits, and an old version of a file in VS Code."
  (:require [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private changed-path "src/demo/util.cljc")

(defn- with-history!
  "The folder, whose file had one more definition in the commit before the
  last."
  []
  (let [folder (fixtures/copy! "test/e2e/fixtures/demo")
        text-now (fixtures/read-text folder changed-path)]
    (fixtures/write! folder changed-path (str text-now "\n(defn retired [] :long-ago)\n"))
    (fixtures/commit! folder "Add retired")
    (fixtures/write! folder changed-path text-now)
    (fixtures/commit! folder "Remove retired")
    folder))

(defn- caption-becomes! [frame wanted]
  (wait/until #(p/let [caption (dom/text frame ".snapshot-caption")]
                 (when (string/includes? (str caption) wanted) caption))
              15000))

(def ^:private snapshot-kinds ["host/snapshot" "host/snapshot-patch"])

(defn- watch-snapshots!
  "For `snapshots-sent`, from here on."
  [frame]
  (dom/evaluate frame "kinds => {
    window.snapshotsSent = [];
    window.addEventListener('message', event => {
      const text = String(event.data);
      window.snapshotsSent.push(...kinds.filter(kind => text.includes(JSON.stringify(kind))));
    });
  }" snapshot-kinds))

(defn- snapshots-sent [frame]
  (p/let [kinds (dom/evaluate frame "() => window.snapshotsSent")]
    (frequencies (js->clj kinds))))

(defn- stepping
  "Both presses come before the first commit is read."
  [page frame]
  (p/let [_ (wait/until #(p/let [ticks (dom/count-of frame ".timeline-tick")] (= 3 ticks)) 15000)
          _ (vscode/focus-cloud! frame)
          _ (watch-snapshots! frame)
          _ (.press (.-keyboard page) "ArrowLeft")
          _ (.press (.-keyboard page) "ArrowLeft")
          caption (caption-becomes! frame "Add retired")
          settled (wait/until #(p/let [reading? (dom/present? frame ".hud-timeline.is-reading")] (not reading?)) 15000)]
    (check! "two quick steps back show the commit before the last" (and caption settled) caption)))

(defn- editor-text [page]
  (p/let [lines (dom/texts page ".editor-group-container.active .monaco-editor .view-line")]
    (string/replace (string/join "\n" lines) "\u00a0" " ")))

(defn- old-version-in-the-editor [page frame folder]
  (p/let [text-now (fixtures/read-text folder changed-path)
          _ (.press (.-keyboard page) "/")
          _ (wait/until #(dom/present? frame ".hud-search.is-open") 5000)
          _ (.type (.-keyboard page) "demo.util" #js {:delay 20})
          _ (wait/until #(p/let [found (dom/texts frame ".search-option-name")] (some #{"demo.util"} found)) 5000)
          _ (.press (.-keyboard page) "Enter")
          open-button ".hud-inspector .action-button"
          _ (wait/until #(dom/visible? frame open-button) 10000)
          _ (dom/click! frame open-button)
          text-then (wait/until #(p/let [text (editor-text page)] (when (string/includes? text "retired") text)) 15000)
          _ (.type (.-keyboard page) "typed" #js {:delay 20})
          after-typing (editor-text page)]
    (check! "Open from an earlier commit shows the file as it was then" (some? text-then) after-typing)
    (check! "and typing changes nothing" (not (string/includes? after-typing "typed")) after-typing)
    (check! "nor the file on disk" (= text-now (fixtures/read-text folder changed-path)))
    (p/do (.press (.-keyboard page) "Escape")
          (vscode/run-command! page "View: Close Editor"))))

(defn- playing [page frame]
  (p/let [caption (caption-becomes! frame "Add retired")
          _ (vscode/focus-cloud! frame)
          _ (.press (.-keyboard page) "Space")
          ended (caption-becomes! frame "Working tree")]
    (check! "the cloud is still at the commit after" (some? caption) caption)
    (check! "Space plays the commits up to now" (some? ended) ended)))

(defn- sending [frame]
  (p/let [sent (snapshots-sent frame)]
    (check! "each step sent only what changed" (= ["host/snapshot-patch"] (keys sent)) sent)))

(check/run!
 (fn []
   (p/let [folder (with-history!)
           {:keys [page]} (vscode/launch! folder)
           frame (vscode/enter-cloud! page)]
     (p/do (stepping page frame)
           (old-version-in-the-editor page frame folder)
           (playing page frame)
           (sending frame)))))
