(ns codecloud.model.config-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.model.config :as config]
            [codecloud.protocol :as protocol]))

(deftest validates-cloud-file-values
  (let [{validated :config problems :problems}
        (config/validate {:ignore ["dev/"] :weights {:lines 0.5 :dependents 2 :mood 3 :functions -1}
                          :extensions [".CLJ" "cljs"]})]
    (is (= ["dev/"] (:ignore validated)))
    (is (= {:lines 0.5 :dependents 2} (:weights validated)))
    (is (= ["clj" "cljs"] (:extensions validated)))
    (is (= 1 (count problems))))
  (is (= {:config {:main-folder "code/app"} :problems []} (config/validate {:main-folder "./code\\app/"})))
  (is (= [{} {}] (map (comp :config config/validate) [{:main-folder "./"} {:main-folder ["app"]}])) "a folder's path and no other")
  (testing "values of the wrong shape are dropped with a problem each"
    (let [{validated :config problems :problems} (config/validate {:ignore "dev/" :extensions "clj"})]
      (is (= {} validated))
      (is (= 2 (count problems)))))
  (is (seq (:problems (config/validate [1 2 3])))))

(deftest reads-cloud-files-and-deps-edn
  (is (= {:config {} :problems []} (config/cloud-file-config "  \n")))
  (is (= ["out/" "target/" ".shadow-cljs/" ".cpcache/"]
         (:ignore (:config (config/cloud-file-config config/cloud-file-template)))))
  (is (seq (:problems (config/cloud-file-config "{:ignore [\"a\""))))
  (is (= {:ignore ["resources/"]}
         (:config (config/deps-edn-config "{:paths [\"src\"] :codecloud/config {:ignore [\"resources/\"]}}"))))
  (is (= {} (:config (config/deps-edn-config "{:paths [\"src\"] :deps {}}"))))
  (testing "tagged literals in deps.edn do not break reading"
    (is (= {} (:config (config/deps-edn-config "{:aliases {:x {:jvm-opts #env FOO}}}"))))))

(deftest the-templates-examples-work-once-their-semicolons-are-gone
  (let [uncommented (string/replace config/cloud-file-template #"(?m)^ ;; (:models|:commands|   )" " $1")
        {:keys [problems] {:keys [models commands]} :config} (config/cloud-file-config uncommented)]
    (is (= [] problems))
    (is (= [{:file "scene.py"}] models))
    (is (= [{:title "Serve this folder" :shell "python3 -m http.server 8000 --bind 127.0.0.1" :window "8000"}] commands)))
  (is (= {} (select-keys (:config (config/cloud-file-config config/cloud-file-template)) [:models :commands]))))

(deftest combines-with-precedence
  (let [combined (config/combine {:ignore ["a/"] :weights {:lines 2.0} :extensions ["clj"]}
                                 {:ignore ["b/" "a/"] :weights {:functions 0.5} :extensions ["cljs"]})]
    (is (= ["a/" "b/"] (:ignore combined)))
    (is (= {:functions 0.5 :references 1.0 :lines 2.0} (:weights combined)))
    (is (= ["cljs"] (:extensions combined))))
  (is (= (:extensions config/default-config) (:extensions (config/combine {:ignore ["a/"]})))))

(deftest validates-includes-and-views
  (let [{validated :config problems :problems}
        (config/validate {:include ["src/"]
                          :views {:ui ["src/ui/"]
                                  "server side" {:include ["src/server/"] :ignore ["**/legacy/"]}
                                  :broken {:include "src/"}}})]
    (is (= ["src/"] (:include validated)))
    (is (= {"ui" {:include ["src/ui/"] :ignore []}
            "server side" {:include ["src/server/"] :ignore ["**/legacy/"]}}
           (:views validated)))
    (is (= 1 (count problems))))
  (is (seq (:problems (config/validate {:views ["src/"]}))))
  (testing "views from deps.edn and the cloud file merge by name"
    (is (= #{"a" "b"} (set (keys (:views (config/combine {:views {"a" {:include ["x/"] :ignore []}}}
                                                          {:views {"b" {:include ["y/"] :ignore []}}}))))))))

(deftest validates-flags
  (let [{validated :config problems :problems}
        (config/validate {:flags {:todo ["TODO" "FIXME" ""]
                                  'blocking ['Thread/sleep 'deref "deref"]
                                  :broken "TODO"}})]
    (is (= {"todo" {:text ["TODO" "FIXME"] :symbols []}
            "blocking" {:text ["deref"] :symbols ["Thread/sleep" "deref"]}}
           (:flags validated)))
    (is (= 1 (count problems))))
  (is (= {"todo" {:text ["TODO" "FIXME" "HACK"] :symbols []}}
         (:flags (:config (config/cloud-file-config config/cloud-file-template)))))
  (testing "flags from deps.edn and the cloud file merge by name"
    (is (= #{"a" "b"} (set (keys (:flags (config/combine {:flags {"a" {:text ["x"] :symbols []}}}
                                                          {:flags {"b" {:text [] :symbols ["y"]}}}))))))))

(deftest validates-complection-limits
  (let [{validated :config problems :problems}
        (config/validate {:complection {:lines 40 :branches 0 :nesting -1 :mood 3}})]
    (is (= {:lines 40 :branches 0} (:complection validated)))
    (is (= [":complection accepts non-negative numbers for :lines, :branches, :nesting, :asynchronous, and :state."]
           problems)))
  (is (seq (:problems (config/validate {:complection [40]}))))
  (testing "limits from deps.edn and the cloud file merge by measurement"
    (is (= {:lines 40 :state 4}
           (:complection (config/combine {:complection {:lines 30 :state 4}}
                                         {:complection {:lines 40}}))))))

(deftest validates-models
  (let [{:keys [config problems]} (config/validate {:models ["scene.py"
                                                             {:file "./made/hills.glb" :scale 20 :around? true}
                                                             {:file "scene.mjs" :run ["node" "tools/build.mjs"]}
                                                             {:file "a.glb" :scale 0} {:scale 3} {:file "b.mjs" :run "node build.mjs"} 7]})]
    (is (= [{:file "scene.py"}
            {:file "made/hills.glb" :scale 20 :around? true}
            {:file "scene.mjs" :run ["node" "tools/build.mjs"]}]
           (:models config)))
    (is (= 4 (count problems)) "each entry that isn't valid is named"))
  (is (seq (:problems (config/validate {:models "scene.py"})))))

(deftest a-command-has-a-title-and-something-to-run
  (is (= {:title "Clay: show this file" :command "calva.runCustomREPLCommand" :args {:snippet "(make! \"$file\")"} :window "1971"}
         (config/command-entry {:title " Clay: show this file " :command "calva.runCustomREPLCommand"
                                :args {:snippet "(make! \"$file\")"} :window 1971})))
  (is (= {:title "Notebook server" :shell "jupyter lab --port 8888" :window "8888/lab"}
         (config/command-entry {:title "Notebook server" :shell "jupyter lab --port 8888" :window "8888/lab"})))
  (is (= {:title "Both" :command "calva.loadFile"}
         (config/command-entry {:title "Both" :command "calva.loadFile" :shell "ls"}))
      "a command wins over a command line")
  (is (nil? (config/command-entry {:title "Nothing to run"})))
  (is (nil? (config/command-entry {:title " " :command "calva.loadFile"})) "a command needs a title")
  (is (nil? (config/command-entry "calva.loadFile")))
  (testing "a cloud file lists them, and hears of one that would not run"
    (let [{:keys [config problems]} (config/validate {:commands [{:title "Run the tests" :shell "npm test"} {:title "Nothing to run"}]})]
      (is (= [{:title "Run the tests" :shell "npm test"}] (:commands config)))
      (is (= 1 (count problems)))
      (is (string/includes? (first problems) "Nothing to run")))
    (is (seq (:problems (config/validate {:commands {:title "Run the tests"}}))))))

(deftest validates-color-layers
  (let [{validated :config problems :problems}
        (config/validate {:color-layers {:long {:metric :lines :colors ["green" "Red"]}
                                         "tests" {:label "Test code" :patterns ["test/"] :color "#ff66aa"}
                                         :moody {:metric :mood :colors ["green" "red"]}
                                         :pale {:patterns ["src/"] :color "chartreuse"}}})]
    (is (= {:cloud/long {:key :cloud/long :label "long" :metric :lines :colors ["green" "Red"]}
            :cloud/tests {:key :cloud/tests :label "Test code" :patterns ["test/"] :colors ["#ff66aa"]}}
           (:color-layers validated)))
    (is (= 2 (count problems)))
    (is (= [:cloud/long :cloud/tests] (map :key (config/color-layer-specs validated)))))
  (is (seq (:problems (config/validate {:color-layers [:long]}))))
  (testing "a layer may shade pages by how often a flag matches"
    (is (= {:cloud/waits {:key :cloud/waits :label "Waits" :metric [:flag "blocking"] :colors ["gray" "purple"]}}
           (:color-layers (:config (config/validate {:color-layers {:waits {:label "Waits" :flag :blocking
                                                                            :colors ["gray" "purple"]}}})))))
    (is (seq (:problems (config/validate {:color-layers {:waits {:flag :blocking :colors ["gray"]}}})))
        "a flag layer needs two colors, as a measurement layer does"))
  (testing "layers from deps.edn and the cloud file merge by name"
    (is (= #{:cloud/a :cloud/b}
           (set (keys (:color-layers (config/combine {:color-layers {:cloud/a {:key :cloud/a}}}
                                                     {:color-layers {:cloud/b {:key :cloud/b}}}))))))))

(defn- with-view
  "The text once the view is saved in it, as an editor would change it."
  [text view-label selection]
  (let [{[line column end-line end-column] :span added :text} (config/view-edit text view-label selection)
        lines (string/split text #"\n" -1)
        offset (fn [at-line at-column] (+ (reduce + (map #(inc (count %)) (take at-line lines))) at-column))]
    (str (subs text 0 (offset line column)) added (subs text (offset end-line end-column)))))

(defn- views-in [text]
  (let [{:keys [problems] :as read-file} (config/cloud-file-config text)]
    (or (not-empty problems) (:views (:config read-file)))))

; My linter flags this function and I am not sure why; but it passes the test.
(deftest saves-views-into-cloud-file-text
  (let [view {:include ["/src/ui/"] :ignore ["/src/ui/legacy/"]}
        into-template (with-view config/cloud-file-template "ui" view)
        second-view (with-view into-template "server side" {:include ["/src/server/"]})
        added-map (with-view "{:ignore [\"out/\"]}\n" "ui" view)]
    (is (= {"ui" view} (views-in into-template)))
    (is (= #{"ui" "server side"} (set (keys (views-in second-view)))))
    (is (string/includes? second-view "\n         \"server side\""))
    (is (= {"ui" view} (views-in added-map)))
    (is (= ["out/"] (:ignore (:config (config/cloud-file-config added-map)))))
    (is (:error (config/view-edit "[1 2 3]" "ui" view)))
    (is (:error (config/view-edit "{:views [1]}" "ui" view)))))

(deftest saving-a-view-under-a-name-that-is-taken-replaces-it
  (let [view {:include ["/src/ui/"] :ignore ["/src/ui/legacy/"]}]
    (is (= "{:views {:ui {:include [\"/src/ui/\"] :ignore [\"/src/ui/legacy/\"]} ; the screens\n         :db [\"db/\"]}}"
           (with-view "{:views {:ui {:include [\"old/\"]\n              :ignore []} ; the screens\n         :db [\"db/\"]}}" "ui" view))
        "in its place, with the rest of the file as it was")
    (is (= {"ui" view} (views-in (with-view "{:views {\"ui\" [\"src/ui/\"]}}" "ui" view))) "whichever way the name is written")
    (is (= {"ui" view} (views-in (with-view "{:views {:ui [\"a/\"] \"ui\" [\"b/\"]}}" "ui" view))) "or both")
    (is (= [nil true] (map #(:replaced? (config/view-edit "{:views {:ui [\"a/\"]}}" % view)) ["db" "ui"])) "and the person can be told")
    (is (string/includes? (:error (config/view-edit "{:views {:ui nil}}" "ui" view)) "neither a map nor a vector"))))

(deftest recognizes-source-paths
  (is (fixtures/source-path? config/default-config "src/a/b.cljc"))
  (is (fixtures/source-path? config/default-config "bb/task.bb"))
  (is (fixtures/source-path? config/default-config "deps.edn") "EDN is a file type")
  (is (fixtures/source-path? config/default-config "README.md") "and Markdown another")
  (is (not (fixtures/source-path? config/default-config "package-lock.json")) "a lock file stays out"))

(deftest protocol-round-trip
  (let [original (protocol/message :host/snapshot {:snapshot {:namespaces {"a" {:kind :namespace :requires #{"b"}}}}})
        decoded (protocol/decode (protocol/encode original))]
    (is (= original (dissoc decoded :protocol/version)))
    (is (number? (:protocol/version decoded))))
  (is (nil? (protocol/decode "not edn {")))
  (is (nil? (protocol/decode "[1 2 3]"))))

(deftest reads-every-known-language-unless-narrowed
  (testing "a cloud without :extensions or :languages reads every known language and file type"
    (is (fixtures/source-path? config/default-config "web/app.ts"))
    (is (fixtures/source-path? config/default-config "native/filter.c"))
    (is (fixtures/source-path? config/default-config "bin/deploy"))
    (is (fixtures/source-path? config/default-config "notes.txt"))
    (is (not (fixtures/source-path? config/default-config "notes.adoc"))))
  (testing ":languages narrows the cloud and names languages by id, label, or tag"
    (let [{narrowed :config problems :problems} (config/validate {:languages [:clojure "Python" 'c++ :cobol]})]
      (is (= [:clojure :python :cpp] (:languages narrowed)))
      (is (= 1 (count problems)))
      (is (string/includes? (first problems) ":cobol"))
      (is (fixtures/source-path? narrowed "src/app.py"))
      (is (not (fixtures/source-path? narrowed "web/app.js")))
      (is (config/language-wanted? narrowed :cpp))
      (is (not (config/language-wanted? narrowed :shell)))))
  (testing ":extensions lists exactly the types to read, and types no language claims read as plain text"
    (let [listed {:extensions ["clj" "txt"]}]
      (is (fixtures/source-path? listed "notes.txt"))
      (is (not (fixtures/source-path? listed "web/app.js")))
      (is (= ["clj" "txt"] (config/read-extensions listed)))))
  (is (some #{"py"} (config/read-extensions config/default-config)))
  (is (= ["py" "pyi" "pyw"] (config/read-extensions {:languages [:python]}))))
