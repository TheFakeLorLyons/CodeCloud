(ns vscode-editing
  "Editing in the cloud, beside writes from outside."
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def util-path "src/demo/util.cljc")

(defn- keyboard [frame] (.-keyboard (.page frame)))

(defn- notices [frame]
  (dom/texts frame ".hud-notices .notice span"))

(defn- clear-notices! [frame]
  (dom/evaluate frame "() => document.querySelectorAll('.hud-notices .notice button').forEach(button => button.click())"))

(defn- saving [frame folder]
  (p/let [_ (.press (keyboard frame) "End")
          _ (.type (keyboard frame) " ;; first" #js {:delay 20})
          _ (.press (keyboard frame) "Control+s")
          saved (wait/until #(string/includes? (fixtures/read-text folder util-path) " ;; first") 8000)]
    (check! "an edit in the cloud reaches the file once saved" saved (fixtures/read-text folder util-path))))

(defn- after-outside-write [frame folder]
  (p/let [_ (.press (keyboard frame) "Escape")
          _ (.press (keyboard frame) "Escape")
          ;; The cloud lets the file's buffer go once the next analysis catches up.
          _ (wait/pause 6000)
          _ (fixtures/write! folder util-path (str (fixtures/read-text folder util-path) "\n;; written outside\n"))
          _ (wait/pause 5000)
          editing (vscode/edit-in-cloud! (.page frame) util-path)
          ;; Keys typed outside the code would work the cloud's shortcuts.
          _ (when editing
              (p/do (.press (keyboard frame) "End")
                    (.type (keyboard frame) " ;; second" #js {:delay 20})
                    (wait/pause 1500)
                    (.press (keyboard frame) "Control+s")))
          reached (wait/until #(let [text (fixtures/read-text folder util-path)]
                                 (and (string/includes? text " ;; second") (string/includes? text ";; written outside")))
                              8000)]
    (check! "a click on the code edits it again after the outside write" editing)
    (check! "after the outside write, edits in the cloud still reach the file" reached (fixtures/read-text folder util-path))))

(defn- under-unsaved-edits [frame folder]
  (p/let [;; CodeCloud takes a write within three seconds of a save as the
          ;; save's own, so the agent's write waits longer than that.
          _ (wait/pause 3500)
          editing (dom/focused? frame "edit-input")
          _ (when editing (.type (keyboard frame) " ;; unsaved" #js {:delay 20}))
          _ (wait/pause 1500)
          _ (clear-notices! frame)
          _ (fixtures/write! folder util-path (str (fixtures/read-text folder util-path) ";; another outside\n"))
          warned (wait/until #(p/let [found (notices frame)]
                                (some (fn [notice] (string/includes? notice "changed src/demo/util.cljc on disk while edits made here are unsaved")) found))
                             12000)
          layering (dom/evaluate frame "() => {
              const notice = [...document.querySelectorAll('.hud-notices .notice')].pop();
              const inspector = document.querySelector('.hud-inspector.is-open');
              if (!notice || !inspector) return {notice: !!notice, inspector: !!inspector};
              const box = notice.getBoundingClientRect(), pane = inspector.getBoundingClientRect();
              const x = Math.max(box.left + 8, pane.left + 24), y = box.top + box.height / 2;
              const hit = document.elementFromPoint(x, y);
              return {overlaps: x < box.right - 40 && y > pane.top, onTop: !!hit && notice.contains(hit)};
            }")]
    (check! "a change under unsaved edits says what saving them will do" (some? warned))
    (check! "the notice shows above the details pane where they meet"
            (or (not (get layering "overlaps")) (get layering "onTop")) (js->clj layering))))

(defn- refused-save [frame folder]
  (p/let [_ (.press (keyboard frame) "Control+s")
          refused (wait/until #(p/let [found (notices frame)]
                                 (some (fn [notice] (string/includes? notice "VS Code did not save src/demo/util.cljc")) found))
                              8000)
          saved (string/includes? (fixtures/read-text folder util-path) ";; unsaved")]
    (check! "a save VS Code refuses says so in the cloud, unless VS Code saved" (or refused saved)
            {:refused refused :saved saved})))

(check/run!
 (fn []
   (p/let [folder (fixtures/copy! "test/e2e/fixtures/demo")
           config-file (path/join (job/work-directory) "standin.json")
           [settings options] (vscode/stand-in-options config-file)
           ;; At 100 the first press of the zoom-out key opens the cloud.
           editor (vscode/launch! folder (assoc settings "codecloud.zoomOutThreshold" 100) options)
           page (:page editor)
           frame (vscode/enter-cloud! page)
           _ (vscode/connect-stand-in! editor config-file)
           counted (wait/until #(p/let [text (dom/text frame ".agents-count")] (when (= "1" text) text)) 15000)
           editing (vscode/edit-in-cloud! page util-path)]
     (check! "an agent is connected, so changes from outside count" (= "1" counted) counted)
     (check! "a click on util's code edits it" editing)
     (p/do (saving frame folder)
           (after-outside-write frame folder)
           (under-unsaved-edits frame folder)
           (refused-save frame folder)))))
