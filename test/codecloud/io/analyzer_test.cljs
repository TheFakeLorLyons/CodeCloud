(ns codecloud.io.analyzer-test
  "Reading a working tree again reuses what hasn't changed."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [cljs.test :refer [async deftest is]]
            [clojure.string :as string]
            [codecloud.fixtures :as fixtures]
            [codecloud.io.analyzer :as analyzer]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.config :as config]))

(defn- write! [folder relative text]
  (let [file-path (path/join folder relative)]
    (.mkdirSync fs (path/dirname file-path) #js {:recursive true})
    (.writeFileSync fs file-path text)))

(defn- requires-of [snapshot namespace-id]
  (get-in snapshot [:namespaces namespace-id :requires]))

(defn- git! [folder & arguments]
  (.execFileSync child-process "git"
                 (into-array (concat ["-c" "user.name=test" "-c" "user.email=test@localhost" "-c" "commit.gpgsign=false"]
                                     arguments))
                 #js {:cwd folder :stdio "pipe"}))

(defn- measured-by-page [snapshot metric]
  (into {}
        (keep (fn [[page-id page]] (some->> (get-in page [:metrics metric]) (vector page-id))))
        (:namespaces snapshot)))

(defn- changed-lines-by-page [snapshot]
  (measured-by-page snapshot :changed-lines))

(deftest reading-again-reuses-what-has-not-changed
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-analyzer-"))
          configuration (config/combine)
          reader (analyzer/create-analyzer {:root-directory folder})
          read! (fn [unsaved] (analyzer/analyze-working-tree reader configuration {:open-text unsaved}))
          no-unsaved (constantly nil)
          earlier (atom nil)
          minute-ago (/ (- (js/Date.now) 60000) 1000)]
      (write! folder "src/app/core.clj" "(ns app.core (:require [app.util :as util]))\n(defn start [] (util/helper))\n")
      (write! folder "src/app/util.clj" "(ns app.util)\n(defn helper [] 1)\n")
      (.utimesSync fs (path/join folder "src/app/core.clj") minute-ago minute-ago)
      (-> (read! no-unsaved)
          (.then (fn [{:keys [snapshot]}]
                   (reset! earlier snapshot)
                   (is (= ["app.util"] (requires-of snapshot "app.core")))
                   (is (= {"src/app/core.clj" true "src/app/util.clj" false}
                          (update-vals (:stamps @(:known reader)) :settled?))
                       "a file changed just now is read again next time, in case a coarse clock hides a change")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (identical? @earlier snapshot) "with nothing changed, the same snapshot")
                   (write! folder "src/app/util.clj" "(ns app.util (:require [app.core]))\n(defn helper [] 2)\n")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (not (identical? @earlier snapshot)))
                   (is (= ["app.core"] (requires-of snapshot "app.util")) "a change made at once is read")
                   (reset! earlier snapshot)
                   (read! {"src/app/core.clj" "(ns app.core)\n(defn start [] 0)\n"})))
          (.then (fn [{:keys [snapshot]}]
                   (is (= [] (requires-of snapshot "app.core")) "unsaved text counts over the file")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= ["app.util"] (requires-of snapshot "app.core")) "and the file counts again once it is gone")
                   (.unlinkSync fs (path/join folder "src/app/util.clj"))
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= #{"app.core"} (set (keys (:namespaces snapshot)))))
                   (is (= ["src/app/core.clj"] (keys (:stamps @(:known reader)))) "a deleted file's stamp goes with it")
                   (is (= 1 (count (:working-facts @(:known reader)))) "the cache keeps what the last reading used")))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (fixtures/remove-folder! folder)
                      (done)))))))

(deftest a-refresh-brings-in-the-files-of-a-language-learned-since
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-analyzer-"))
          reader (analyzer/create-analyzer {:root-directory folder})
          pages! (fn []
                   (.then (analyzer/analyze-working-tree reader (config/combine) {:open-text (constantly nil)})
                          (fn [{:keys [snapshot]}] (set (keys (:namespaces snapshot))))))]
      (git! folder "init" "-q")
      (write! folder "src/app/core.clj" "(ns app.core)\n(defn start [] 1)\n")
      (write! folder "src/app/garden.sprig" "plant fern\n")
      (-> (pages!)
          (.then (fn [pages]
                   (is (= #{"app.core"} pages))
                   (catalog/learn-editor-languages! [{:id "sprig" :label "Sprig" :extensions ["sprig"]}])
                   (analyzer/forget-work! reader)
                   (pages!)))
          (.then (fn [pages] (is (= 2 (count pages)) (str "the pages are " pages))))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (catalog/learn-editor-languages! [])
                      (.rmSync fs folder #js {:recursive true :force true})
                      (done)))))))

(deftest ignored-folders-and-files-are-listed-and-read-when-chosen
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-ignored-"))
          reader (analyzer/create-analyzer {:root-directory folder})
          configuration (assoc (config/combine) :ignore ["out/"])
          read! (fn [shown] (analyzer/analyze-working-tree reader (assoc configuration :shown-ignored shown) {}))
          page-names (fn [snapshot] (set (map :name (vals (:namespaces snapshot)))))]
      (.execFileSync child-process "git" #js ["init" "-q"] #js {:cwd folder})
      (write! folder ".gitignore" "target/\n*.log\n")
      (write! folder "src/app/core.clj" "(ns app.core)\n(defn start [] 1)\n")
      (write! folder "target/gen/made.clj" "(ns app.made)\n(defn built [] 2)\n")
      (write! folder "out/main.clj" "(ns app.out)\n")
      (write! folder "notes.md" "# Notes\n")
      (write! folder "notes.adoc" "= Notes\n")
      (write! folder "debug.log" "started\n")
      (write! folder "docs/cloud.png" "not really a picture")
      (-> (analyzer/ignored-entries reader configuration "")
          (.then (fn [{:keys [entries more]}]
                   (is (= [{:path "out/" :folder? true :reason :cloud}
                           {:path "target/" :folder? true :reason :git}
                           {:path ".gitignore" :folder? false :reason :type}
                           {:path "debug.log" :folder? false :reason :git}
                           {:path "notes.adoc" :folder? false :reason :type}]
                          entries))
                   (is (zero? more))
                   (analyzer/ignored-entries reader configuration "target/")))
          (.then (fn [{:keys [entries]}]
                   (is (= [{:path "target/gen/" :folder? true}] entries) "an ignored folder lists what it holds")
                   (analyzer/ignored-entries reader configuration "../")))
          (.then (fn [{:keys [entries]}]
                   (is (empty? entries) "nothing outside the cloud's folder is listed")
                   (read! [])))
          (.then (fn [{:keys [snapshot]}]
                   (is (= #{"app.core" "notes.md"} (page-names snapshot)) "Markdown, a file type, comes in as a page")
                   (read! ["target/" "notes.adoc"])))
          (.then (fn [{:keys [snapshot]}]
                   (let [by-name (into {} (map (juxt :name identity)) (vals (:namespaces snapshot)))]
                     (is (= #{"app.core" "app.made" "notes.md" "notes.adoc"} (page-names snapshot)) "a chosen folder brings in what it holds")
                     (is (:ignored? (get by-name "app.made")) "marked so it shows gray")
                     (is (:ignored? (get by-name "notes.adoc")) "a file of a kind CodeCloud does not read comes in as text")
                     (is (not (:ignored? (get by-name "app.core"))) "the cloud's own pages stay as they were"))))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (fixtures/remove-folder! folder)
                      (done)))))))

(deftest the-main-folder-of-the-cloud-file-is-heeded
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-main-folder-"))
          reader (analyzer/create-analyzer {:root-directory folder})
          named-with (fn [main-folder]
                       (-> (analyzer/analyze-working-tree reader (assoc (config/combine) :main-folder main-folder) {})
                           (.then (fn [{:keys [snapshot notices]}]
                                    [(get-in snapshot [:namespaces "app.core" :files 0 :path]) notices]))))]
      (write! folder "app/src/app/core.clj" "(ns app.core)\n")
      (write! folder "new/src/app/core.clj" "(ns app.core)\n")
      (-> (js/Promise.all #js [(named-with nil) (named-with "new")])
          (.then (fn [named] (is (= [["app/src/app/core.clj" []] ["new/src/app/core.clj" []]] (vec named)))))
          (.then #(named-with "New"))
          (.then (fn [[named notices]]
                   (is (= "app/src/app/core.clj" named))
                   (is (= ["The cloud has no files in New, the :main-folder of the cloud file. Capitals count."] notices))))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (fixtures/remove-folder! folder)
                      (done)))))))

(deftest windows-line-endings-match-what-git-stores
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-endings-"))
          reader (analyzer/create-analyzer {:root-directory folder})
          configuration (config/combine)
          key-of #(get-in % [:snapshot :namespaces "app.core" :files 0 :content-key])
          working-key (atom nil)]
      (write! folder "src/app/core.clj" "(ns app.core)\r\n(defn start [] 1)\r\n")
      (git! folder "init" "-q")
      (git! folder "config" "core.autocrlf" "true")
      (git! folder "add" ".")
      (git! folder "commit" "-q" "-m" "first")
      (-> (analyzer/analyze-working-tree reader configuration {})
          (.then (fn [read]
                   (reset! working-key (key-of read))
                   (analyzer/history reader configuration 1)))
          (.then (fn [[commit]] (analyzer/analyze-commit reader configuration commit)))
          (.then (fn [read]
                   (is (some? @working-key))
                   (is (= @working-key (key-of read)) "so a step into history reads no unchanged file again")))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (fixtures/remove-folder! folder)
                      (done)))))))

(deftest pages-tell-how-far-they-are-from-the-last-commit
  (async done
    (let [repository (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-changes-"))
          ;; A cloud below the repository's root, as paths from git must not be taken from the root.
          folder (path/join repository "service")
          reader (analyzer/create-analyzer {:root-directory folder})
          read! (fn [unsaved] (analyzer/analyze-working-tree reader (config/combine) {:open-text unsaved}))
          no-unsaved (constantly nil)
          core-text "(ns app.core)\n(defn start []\n  :started)\n"
          util-text "(ns app.util)\n(defn helper [] 1)\n"
          kept-text "(ns app.kept)\n(def kept 1)\n"
          compared-files #(:comparisons @(:known reader))
          compared-before (atom nil)
          earlier (atom nil)]
      (write! folder "src/app/core.clj" core-text)
      (write! folder "src/app/util.clj" util-text)
      (write! folder "src/app/kept.clj" kept-text)
      (git! repository "init" "-q")
      (git! repository "config" "core.autocrlf" "false")
      (-> (read! no-unsaved)
          (.then (fn [{:keys [snapshot]}]
                   (is (= {} (changed-lines-by-page snapshot)) "nothing to compare with before the first commit")
                   (git! repository "add" ".")
                   (git! repository "commit" "-q" "-m" "first")
                   (write! folder "src/app/core.clj" "(ns app.core)\n(defn start []\n  :running)\n")
                   (write! folder "src/app/fresh.clj" "(ns app.fresh)\n(def one 1)\n(def two 2)\n")
                   (write! folder "src/app/kept.clj" (string/replace kept-text "\n" "\r\n"))
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= {"app.core" 1 "app.fresh" 3} (changed-lines-by-page snapshot))
                       "an edited line and a new file, while other line endings alone are no change")
                   (is (= {"app.core" 1 "app.fresh" 1} (measured-by-page snapshot :changes))
                       "a line replaced is one change, and so is a new file")
                   (is (= core-text (get-in snapshot [:namespaces "app.core" :files 0 :base-text])))
                   (is (= "" (get-in snapshot [:namespaces "app.fresh" :files 0 :base-text])))
                   (is (nil? (get-in snapshot [:namespaces "app.kept" :files 0 :base-text])))
                   (reset! compared-before (compared-files))
                   (write! folder "src/app/core.clj" "(ns app.core)\n(defn start [now]\n  :running)\n")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= {"app.core" 2 "app.fresh" 3} (changed-lines-by-page snapshot)) "the next save counts anew")
                   (is (= #{"src/app/fresh.clj" "src/app/kept.clj"}
                          (into #{} (keep (fn [[file-path comparison]] (when (identical? comparison (get @compared-before file-path)) file-path)))
                                (compared-files)))
                       "and only the file saved is compared again")
                   (read! {"src/app/util.clj" (str util-text "(def extra 2)\n")})))
          (.then (fn [{:keys [snapshot]}]
                   (is (= 1 (get (changed-lines-by-page snapshot) "app.util"))
                       "unsaved text counts though the file is as committed")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (reset! earlier snapshot)
                   (git! repository "add" ".")
                   (git! repository "commit" "-q" "-m" "second")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (not (identical? @earlier snapshot)) "a commit makes a new snapshot though no file changed")
                   (is (= {} (changed-lines-by-page snapshot)))
                   (git! repository "mv" "service/src/app/util.clj" "service/src/app/tools.clj")
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= {} (changed-lines-by-page snapshot)) "a file only moved has no changed lines")
                   (is (nil? (:gone-files snapshot)) "nor is it gone")
                   (.rmSync fs (path/join folder "src/app/kept.clj"))
                   (read! no-unsaved)))
          (.then (fn [{:keys [snapshot]}]
                   (is (= ["src/app/kept.clj"] (:gone-files snapshot)))))
          (.catch (fn [error] (is (nil? error) (str "the reading failed: " (.-message error)))))
          (.finally (fn []
                      (fixtures/remove-folder! repository)
                      (done)))))))
