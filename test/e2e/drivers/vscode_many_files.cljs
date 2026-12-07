(ns vscode-many-files
  "A cloud of a generated folder of many files in a real VS Code."
  (:require [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.many-files :as many-files]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- shown-notice [frame notice]
  (wait/until #(p/let [texts (dom/texts frame ".hud-notices .notice")]
                 (some (fn [text] (when (string/includes? text notice) text)) texts))
              120000 500))

(check/run!
 (fn []
   (let [directory (many-files/write-project!)
         notice (many-files/notice)]
     (fixtures/write! directory "codecloud.cld" "{:ignore []}\n")
     (fixtures/init! directory)
     (p/let [editor (vscode/launch! directory)
             page (:page editor)
             frame (vscode/enter-cloud! page)
             noted (when notice (shown-notice frame notice))
             ;; A cloud of thousands of pages draws slowly while its layout settles.
             _ (dom/click! frame ".totals-toggle" 120000)
             counted (many-files/counted-pages frame 120000)
             notifications (vscode/notifications page)
             log (vscode/extension-log editor)]
       (check! (str "the cloud opens on " many-files/file-count " files") (some? frame))
       (when notice
         (check! (str "it notes the source files past the first " many-files/analyzed-limit) (some? noted)))
       (check! "the totals count the pages read by language" (some? counted) (many-files/expected-pages))
       (check! "the extension host keeps running" (not-any? #(string/includes? % "terminated") notifications) notifications)
       (check! "CodeCloud logs no failed analysis" (not (string/includes? log "Analysis failed")) log)))))
