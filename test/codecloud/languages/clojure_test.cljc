(ns codecloud.languages.clojure-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.model.uses :as uses]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.repl-state :as repl-state]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.wording :as wording]))

(defn- paths-by-page [texts & settings]
  (update-vals (:namespaces (apply fixtures/snapshot-of-texts texts settings)) #(mapv :path (:files %))))

(defn- declaring
  "{path text} of files that hold nothing but the ns form of one namespace."
  [namespace-name & paths]
  (into {} (map (fn [path] [path (str "(ns " namespace-name ")")])) paths))

(def ^:private with-a-copy
  "A project, an old copy of it, and notes that begin with the ns form of
  what they are about."
  {"orchard/src/orchard/soil.clj" "(ns orchard.soil)\n(defn moisture [bed] (:water bed))"
   "orchard/src/orchard/core.clj" "(ns orchard.core (:require [orchard.soil :as soil :refer [moisture]]))\n(defn water [bed] (soil/moisture bed) (moisture bed))"
   "orchard-old/src/orchard/soil.clj" "(ns orchard.soil)\n\n\n(defn moisture [bed] (* 2 (:water bed)))"
   "orchard-old/src/orchard/core.clj" "(ns orchard.core (:require [orchard.soil :as soil :refer [moisture]]))\n(defn water [bed] (soil/moisture bed) (moisture bed))"
   "orchard-old/src/orchard/trees.clj" "(ns orchard.trees)\n(defn shade [bed] (orchard.soil/moisture bed))"
   "orchard-old/run.sh" "clojure -M -m orchard.core\n"
   "orchard-old/notes/soil_plan.clj" "(ns orchard.soil)\n;; Pages of plans.\n(ns orchard.trees)\n"})

(deftest files-of-one-namespace-in-several-places-have-pages-of-their-own
  (is (= {"orchard.soil" ["orchard/src/orchard/soil.clj"]
          "orchard.core" ["orchard/src/orchard/core.clj"]
          "orchard.trees" ["orchard-old/src/orchard/trees.clj"]
          "orchard-old/src/orchard/soil.clj" ["orchard-old/src/orchard/soil.clj"]
          "orchard-old/src/orchard/core.clj" ["orchard-old/src/orchard/core.clj"]
          "orchard-old/notes/soil_plan.clj" ["orchard-old/notes/soil_plan.clj"]
          "orchard-old/run.sh" ["orchard-old/run.sh"]}
         (paths-by-page with-a-copy)))
  (testing "notes alone keep the name, as no other file claims it"
    (is (= {"orchard.soil" ["notes/plan.clj"]} (paths-by-page (declaring "orchard.soil" "notes/plan.clj")))))
  (testing "the name goes to the file that Clojure would load, then to a source folder's, then to the one fewer folders down"
    (doseq [[named other] [["a/b/src/orchard/soil.clj" "a/soil_plan.clj"]
                           ["app/made/src/orchard/soil.clj" "test/orchard/soil.clj"]
                           ["source/orchard/soil.clj" "resources/orchard/soil.clj"]
                           ["notebooks/orchard/soil.clj" "notebooks/deprecated/orchard/soil.clj"]]]
      (is (= {"orchard.soil" [named] other [other]}
             (paths-by-page (declaring "orchard.soil" named other))))))
  (testing "then by the alphabet, whatever the capitals, with a longer name after the one it begins with"
    (doseq [[named other] [["app/src/orchard/soil.clj" "app-old/src/orchard/soil.clj"]
                           ["app/src/orchard/soil.clj" "App-old/src/orchard/soil.clj"]
                           ["notes/soil.clj" "notes/soil-old.clj"]
                           ["notes/soil.clj" "notes/soil copy.clj"]]]
      (is (= {"orchard.soil" [named] other [other]}
             (paths-by-page (declaring "orchard.soil" named other))))))
  (testing "but never to an ignored file, whose coming renames no other page"
    (let [texts (declaring "orchard.soil" "notes/soil_plan.clj" "made/src/orchard/soil.clj")]
      (is (= {"orchard.soil" ["notes/soil_plan.clj"] "made/src/orchard/soil.clj" ["made/src/orchard/soil.clj"]}
             (paths-by-page texts :ignored #{"made/src/orchard/soil.clj"}))))))

(deftest the-main-folder-has-the-names
  (is (= {"orchard.soil" ["orchard-old/src/orchard/soil.clj"]
          "orchard.core" ["orchard-old/src/orchard/core.clj"]
          "orchard.trees" ["orchard-old/src/orchard/trees.clj"]
          "orchard/src/orchard/soil.clj" ["orchard/src/orchard/soil.clj"]
          "orchard/src/orchard/core.clj" ["orchard/src/orchard/core.clj"]
          "orchard-old/notes/soil_plan.clj" ["orchard-old/notes/soil_plan.clj"]
          "orchard-old/run.sh" ["orchard-old/run.sh"]}
         (paths-by-page with-a-copy :main-folder "orchard-old"))
      "before a source folder and fewer folders, but not for notes")
  (testing "a file outside every copy means the main one"
    (let [edges-with (fn [& settings]
                       (into #{}
                             (map (juxt :from :to))
                             (:edges (apply fixtures/snapshot-of-texts
                                            (assoc (dissoc with-a-copy "orchard-old/run.sh") "try.clj" "(ns try (:require [orchard.core]))")
                                            settings))))]
      (is (contains? (edges-with) ["try" "orchard.core"]))
      (is (contains? (edges-with :main-folder "orchard-old") ["try" "orchard.core"])))))

(deftest one-namespace-for-several-platforms-is-one-page
  (testing "from one folder or from two source folders"
    (doseq [paths [["src/orchard/soil.clj" "src/orchard/soil.cljc" "src/orchard/soil.cljs"]
                   ["src/clj/orchard/soil.clj" "src/cljs/orchard/soil.cljs"]
                   ["src/cljs/orchard/soil.cljs" "src/clojure/orchard/soil.cljc"]
                   ["client/src/orchard/soil.cljs" "server/src/orchard/soil.clj"]
                   ["sketches/soil.clj" "sketches/soil.cljs"]]]
      (is (= {"orchard.soil" paths} (paths-by-page (apply declaring "orchard.soil" paths))))))
  (testing "a project and its copy each keep their own"
    (is (= {"orchard.soil" ["new/src/clj/orchard/soil.clj" "new/src/cljs/orchard/soil.cljs"]
            "old/src/clj/orchard/soil.clj" ["old/src/clj/orchard/soil.clj" "old/src/cljs/orchard/soil.cljs"]}
           (paths-by-page (declaring "orchard.soil"
                                     "old/src/cljs/orchard/soil.cljs" "new/src/clj/orchard/soil.clj"
                                     "old/src/clj/orchard/soil.clj" "new/src/cljs/orchard/soil.cljs"))))
    (is (= {"orchard.soil" ["new/orchard/soil.cljs"]
            "old/orchard/soil.clj" ["old/orchard/soil.clj" "old/orchard/soil.cljs"]}
           (paths-by-page (declaring "orchard.soil" "new/orchard/soil.cljs" "old/orchard/soil.clj" "old/orchard/soil.cljs")))))
  (testing "also when the copy has the file for another platform"
    (doseq [[other & more] [["old/src/orchard/soil.cljc"]
                            ["old/src/orchard/soil.cljs" "new/src/orchard/core.clj" "old/src/orchard/core.clj"]
                            ["old/src/cljs/orchard/soil.cljs" "new/src/orchard/core.clj" "old/src/clj/orchard/core.clj"]]]
      (is (= {"orchard.soil" ["new/src/orchard/soil.clj"] other [other]}
             (dissoc (paths-by-page (merge (declaring "orchard.soil" "new/src/orchard/soil.clj" other)
                                           (apply declaring "orchard.core" more)))
                     "orchard.core" "old/src/orchard/core.clj" "old/src/clj/orchard/core.clj"))))
    (is (= {"orchard.soil" ["new/src/orchard/soil.cljc" "new/src/orchard/soil.cljs"] "old/src/orchard/soil.clj" ["old/src/orchard/soil.clj"]}
           (paths-by-page (declaring "orchard.soil" "old/src/orchard/soil.clj" "new/src/orchard/soil.cljc" "new/src/orchard/soil.cljs")))
        "of three files, too"))
  (testing "while a client and its server share one, though each has a user of its own"
    (is (= ["client/src/orchard/soil.cljs" "server/src/orchard/soil.clj"]
           (get (paths-by-page (merge (declaring "orchard.soil" "client/src/orchard/soil.cljs" "server/src/orchard/soil.clj")
                                      (declaring "user" "client/dev/user.clj" "server/dev/user.clj")))
                "orchard.soil"))))
  (testing "but not with a file from where Clojure wouldn't load it"
    (doseq [other ["src/orchard/soil2.cljs" "old/soil.cljs"]]
      (is (= {"orchard.soil" ["src/orchard/soil.clj"] other [other]}
             (paths-by-page (declaring "orchard.soil" "src/orchard/soil.clj" other)))))))

(deftest files-that-continue-a-namespace-share-its-page
  (let [continuing (fn [path] {path "(in-ns 'orchard.soil)\n(defn drain [bed] bed)"})]
    (is (= {"orchard.soil" ["src/orchard/soil.clj" "src/orchard/soil/drain.clj" "src/orchard/soil_more.clj"]}
           (paths-by-page (merge (declaring "orchard.soil" "src/orchard/soil.clj")
                                 (continuing "src/orchard/soil/drain.clj")
                                 (continuing "src/orchard/soil_more.clj")))))
    (testing "but not from a folder where the namespace couldn't load them"
      (is (= {"orchard.soil" ["src/orchard/soil.clj"] "notes/try.clj" ["notes/try.clj"]}
             (paths-by-page (merge (declaring "orchard.soil" "src/orchard/soil.clj") (continuing "notes/try.clj"))))))))

(deftest a-namespace-leads-to-the-copy-nearest-to-the-file
  (let [{:keys [namespaces edges] :as snapshot} (fixtures/snapshot-of-texts with-a-copy)
        old-core "orchard-old/src/orchard/core.clj"
        old-soil "orchard-old/src/orchard/soil.clj"
        inbound (fn [page-id] (:inbound-count (first (:definitions (get namespaces page-id)))))
        lines-found (fn [page-id written] (mapv (juxt :namespace-id :line) (definitions/choices snapshot page-id written 10)))]
    (testing "whether it is required, only named, or run by a script"
      (is (= #{["orchard.core" "orchard.soil"] [old-core old-soil] ["orchard.trees" old-soil] ["orchard-old/run.sh" old-core]}
             (into #{} (map (juxt :from :to)) edges)))
      (is (= [2 3] (map inbound ["orchard.soil" old-soil]))))
    (testing "a click on a name goes to that copy, by alias, by refer, and by the namespace's full name"
      (is (= [["orchard.soil" 2]] (lines-found "orchard.core" "soil/moisture") (lines-found "orchard.core" "moisture")))
      (is (= [[old-soil 4]] (lines-found old-core "soil/moisture") (lines-found old-core "moisture")
             (lines-found "orchard.trees" "orchard.soil/moisture"))))
    (testing "once the file with the name is gone, the next one has it"
      (let [{:keys [namespaces edges]} (fixtures/snapshot-of-texts (dissoc with-a-copy "orchard/src/orchard/soil.clj"))]
        (is (= [old-soil] (map :path (:files (get namespaces "orchard.soil")))))
        (is (contains? (into #{} (map (juxt :from :to)) edges) [old-core "orchard.soil"]))))
    (testing "the uses of a copy's definition are found by its namespace"
      (is (= [{:line 2 :column 20} {:line 2 :column 40}]
             (map #(select-keys % [:line :column])
                  (remove :declaration? (uses/places {:path old-core :language :clojure :text (get with-a-copy old-core)}
                                                     (get namespaces old-soil)
                                                     (first (:definitions (get namespaces old-soil)))))))))
    (testing "the REPL loads that copy, in its own namespace"
      (is (= [old-soil old-core] (repl-state/load-order snapshot old-core)))
      (is (= "orchard.core" (get-in (repl-state/follow-page {:snapshot snapshot} old-core) [:repl :following :ns]))))))

(deftest a-copy-says-what-it-is
  (let [{:keys [namespaces] :as snapshot} (fixtures/snapshot-of-texts with-a-copy)
        notes (get namespaces "orchard-old/notes/soil_plan.clj")]
    (is (= {:prefix "orchard-old/notes/" :leaf "soil_plan.clj"} (scene/label-parts notes)))
    (is (= "Declares orchard.soil, as another page does" (wording/kind-description notes)))
    (is (nil? (wording/kind-description (get namespaces "orchard.soil"))))
    (testing "a search for the namespace finds each file, the page that has its name first"
      (is (= ["orchard.soil" "orchard-old/src/orchard/soil.clj" "orchard-old/notes/soil_plan.clj"]
             (scene/search-results (assoc-in snapshot [:namespaces "orchard.soil" :importance] 0) "orchard.soil" some?))))))
