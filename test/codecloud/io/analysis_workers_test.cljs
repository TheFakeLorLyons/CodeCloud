(ns codecloud.io.analysis-workers-test
  "Checks that files read on analysis threads give the facts they give on
  the extension's own thread, with the cloud file's measures and the
  languages learned from VS Code, and that a thread that cannot start
  fails the batch."
  (:require ["path" :as path]
            [cljs.test :refer [async deftest is]]
            [codecloud.fixtures :as fixtures]
            [codecloud.io.analysis-workers :as analysis-workers]
            [codecloud.io.task :as task]
            [codecloud.io.tree-sitter :as tree-sitter]
            [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.config :as config]))

(deftest threads-read-what-this-thread-reads
  (async done
    (let [bundle-directory (path/resolve "dist")
          cloud-file "{:flags {:todo [\"TODO\"] :blocking [Thread/sleep]} :complection {:lines 5}}"
          options (select-keys (config/combine (:config (config/cloud-file-config cloud-file))) [:flags :complection])
          files (conj (vec (for [[file-path text] (fixtures/file-texts fixtures/polyglot-root)]
                             {:path file-path :text text}))
                      {:path "notes/plan.cloudnote" :text "; the plan\nfirst step\n"})
          analyzed-count (atom 0)]
      (catalog/learn-editor-languages! [{:id "cloudnote" :label "Cloud note" :line-comment ";"}]
                                       [{:regex #"^notes/.*\.cloudnote$" :language-id :cloudnote}])
      (-> (task/all [(tree-sitter/load-parser bundle-directory)
                     (analysis-workers/analyze-all bundle-directory options files #(swap! analyzed-count inc))])
          (task/then (fn [[{:keys [parse]} from-threads]]
                       (is (= (mapv (fn [{file-path :path :keys [text]}]
                                      (languages/analyze-file file-path text (assoc options :parse-tree parse)))
                                    files)
                              from-threads))
                       (is (= :cloudnote (:language (peek from-threads)))
                           "a file association learned from VS Code holds on the threads")
                       (is (= (count files) @analyzed-count))))
          (task/recover (fn [error] (is false (task/error-text error))))
          (task/then (fn [_]
                       (catalog/learn-editor-languages! [] [])
                       (done)))))))

(deftest a-thread-that-cannot-start-fails-the-batch
  (async done
    (-> (analysis-workers/analyze-all (path/resolve "test-resources") {} [{:path "a.clj" :text "(ns a)"}] (fn []))
        (task/then (fn [_] (is false "the batch should fail")))
        (task/recover (fn [error] (is (some? error))))
        (task/then (fn [_] (done))))))
