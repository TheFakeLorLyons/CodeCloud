(ns vscode-features
  "VS Code's features with a stand-in extension: Java symbols as
  definitions, a language only the extension declares, Markdown previews
  running extensions' scripts, a notebook, and tabs in the windows menu."
  (:require ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.vscode :as vscode]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private preview-text
  "# Preview notes

```shout
quiet words
```

<img src=\"missing.png\" alt=\"nothing\" onerror=\"document.title = 'unsafe'\"><script>document.title = 'unsafe'</script>
")

(def ^:private notebook-text
  (let [pixel "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg=="]
    (js/JSON.stringify
     (clj->js {:nbformat 4 :nbformat_minor 5
               :metadata {:language_info {:name "python"}}
               :cells [{:cell_type "markdown" :id "notes" :metadata {} :source ["# Notebook notes"]}
                       {:cell_type "code" :id "greeting" :metadata {} :execution_count 1
                        :source ["print(\"hello\")"]
                        :outputs [{:output_type "stream" :name "stdout" :text ["hello\n"]}
                                  {:output_type "display_data" :metadata {}
                                   :data {"image/png" pixel "text/plain" ["<a pixel>"]}}]}]})
     nil 1)))

(defn- symbols [page cloud]
  (p/let [_ (vscode/focus-cloud! cloud)
          _ (.press (.-keyboard page) "/")
          _ (wait/until #(dom/present? cloud ".hud-search.is-open") 5000)
          _ (.type (.-keyboard page) "Main" #js {:delay 20})
          _ (wait/pause 300)
          _ (.press (.-keyboard page) "Enter")
          definitions (wait/until #(p/let [found (dom/texts cloud ".hud-inspector .definition-name")]
                                     (when (every? (set found) ["Main" "main"]) found))
                                  30000)
          _ (.press (.-keyboard page) "Escape")]
    (check! "a Java page's definitions come from the language features VS Code offers" (some? definitions) definitions)))

(defn- editor-language [editor page cloud]
  (p/let [_ (vscode/focus-cloud! cloud)
          _ (dom/click! cloud ".views-button")
          listed (wait/until #(dom/present? cloud ".visibility-section input[data-language='nimbus']") 15000)
          _ (dom/click! cloud ".views-button")
          _ (vscode/focus-cloud! cloud)
          _ (.press (.-keyboard page) "/")
          _ (wait/until #(dom/present? cloud ".hud-search.is-open") 5000)
          _ (.type (.-keyboard page) "greeting" #js {:delay 20})
          _ (wait/pause 300)
          _ (.press (.-keyboard page) "Enter")
          definitions (wait/until #(p/let [found (dom/texts cloud ".hud-inspector .definition-name")]
                                     (when (some #{"Greeting"} found) found))
                                  30000)
          _ (.press (.-keyboard page) "Escape")
          colored (wait/until #(string/includes? (vscode/extension-log editor) "source.nimbus colors Nimbus pages")
                              30000)]
    (check! "a file in a language an extension declares reads as a page, listed by the language's name" (some? listed))
    (check! "its definitions come from the symbols the extension gives" (some? definitions) definitions)
    (check! "and the extension's grammar colors it" (some? colored) (vscode/extension-log editor))))

(defn- markdown-preview [page]
  (p/let [_ (vscode/open-file! page "docs/preview.md")
          _ (vscode/run-command! page "CodeCloud: Open in the Cloud")
          preview (vscode/frame-at page "preview.md?preview=")
          heading (when preview
                    (wait/until #(p/let [found (dom/texts preview "h1")]
                                   (some (fn [text] (when (string/includes? text "Preview notes") text)) found))
                                15000))
          shouted (when preview (dom/text preview "code.language-shout"))
          ran (when preview (dom/evaluate preview "() => document.body.dataset.providerPreview"))
          title (when preview (dom/evaluate preview "() => document.title"))
          _ (when preview (dom/evaluate preview "() => { window.codecloudMarker = 'kept'; }"))
          _ (vscode/open-file! page "docs/preview.md")
          _ (vscode/go-to-line! page 1)
          _ (.press (.-keyboard page) "End")
          _ (.type (.-keyboard page) " revised" #js {:delay 10})
          ;; The cloud draws, and so takes new window content, while in view.
          _ (vscode/enter-cloud! page)
          revised (when preview
                    (wait/until #(p/let [found (dom/texts preview "h1")]
                                   (some (fn [text] (when (string/includes? text "revised") text)) found))
                                15000))
          after-update (when preview
                         (dom/evaluate preview "() => [window.codecloudMarker, document.body.dataset.providerUpdates]"))]
    (check! "a Markdown window shows the page VS Code renders" (some? heading) heading)
    (check! "an extension's preview script runs in it as shipped" (and (= "ran" ran) (= "QUIET WORDS" (string/trim (str shouted))))
            {:ran ran :shouted shouted})
    (check! "while no script the file holds runs" (not= "unsafe" title) title)
    (check! "typing in VS Code's editor updates the page in place, telling the extension's script"
            (and revised (= "kept" (first after-update)) (< 1 (js/Number (second after-update))))
            {:revised revised :after-update after-update})))

(defn- notebook [page]
  (p/let [_ (vscode/open-file! page "docs/notes.ipynb")
          _ (vscode/run-command! page "CodeCloud: Open in the Cloud")
          shown (vscode/frame-at page "notes.ipynb?preview=")
          heading (when shown
                    (wait/until #(p/let [found (dom/texts shown "h1")]
                                   (some (fn [text] (when (string/includes? text "Notebook notes") text)) found))
                                15000))
          code (when shown (dom/text shown "code.language-python"))
          outputs (when shown (dom/texts shown ".notebook-output pre"))
          images (when shown (dom/count-of shown ".notebook-output img[src^='data:image/png']"))]
    (check! "a notebook opens in a window, its Markdown cells as VS Code renders them" (some? heading) heading)
    (check! "with its code and the outputs VS Code holds"
            (and (string/includes? (str code) "print") (some #(string/includes? % "hello") outputs) (= 1 images))
            {:code code :outputs outputs :images images})))

(defn- tabs [cloud]
  (p/let [_ (dom/click! cloud ".windows-button")
          labels (wait/until (fn []
                               (p/let [found (dom/texts cloud ".windows-menu-tabs .windows-menu-item")]
                                 (when (every? (fn [label] (some #(string/includes? % label) found))
                                               ["Main.java" "preview.md" "notes.ipynb"])
                                   found)))
                             15000)
          _ (dom/evaluate cloud "() => [...document.querySelectorAll('.windows-menu-entry')]
                                   .filter(entry => entry.textContent.includes('notes.ipynb'))
                                   .forEach(entry => entry.querySelector('.windows-menu-close').click())")
          closed (wait/until #(p/let [found (dom/count-of cloud ".cloud-window[data-kind='notebook']")] (zero? found)) 10000)
          menu-open (dom/present? cloud ".windows-menu.is-open")
          _ (when-not menu-open (dom/click! cloud ".windows-button"))
          _ (dom/click! cloud ".windows-menu-tabs .windows-menu-item[data-path='docs/notes.ipynb']")
          reopened (wait/until #(dom/present? cloud ".cloud-window[data-kind='notebook']") 15000)]
    (check! "the windows menu lists VS Code's tabs" (some? labels) labels)
    (check! "a notebook's tab opens it in a window again" (and closed reopened) {:closed closed :reopened reopened})))

(check/run!
 (fn []
   (p/let [folder (let [target (fixtures/copy! "test-resources/features" "features")]
                    (fixtures/write! target "codecloud.cld" ";; The cloud the features driver opens.\n{:ignore []}\n")
                    (fixtures/write! target "docs/preview.md" preview-text)
                    (fixtures/write! target "docs/notes.ipynb" notebook-text)
                    (fixtures/commit! target "preview and notebook")
                    target)
           editor (vscode/launch! folder {} {:extension-paths [(path/join (job/root) "test" "e2e" "fixtures" "provider")]})
           page (:page editor)
           _ (vscode/open-file! page "src/app/Main.java")
           cloud (vscode/enter-cloud! page)]
     (p/do (symbols page cloud)
           (editor-language editor page cloud)
           (markdown-preview page)
           (notebook page)
           (p/let [cloud (vscode/enter-cloud! page)]
             (tabs cloud))))))
