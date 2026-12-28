(ns codecloud.presentation.committed-view-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.committed-view :as committed-view]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.ui-state :as ui-state]))

(def ^:private committed-text
  "(ns app.core)\n(def unused 1)\n(def port 8080)\n(start)\n")

(def ^:private current-text
  "(ns app.core)\n(def port 8081)\n(def host \"localhost\")\n(start)\n(stop)\n")

(def ^:private snapshot
  {:id :working-tree
   :namespaces {"app.core" {:files [{:path "src/app/core.clj" :content-key "c1" :line-count 5 :longest-line 22
                                     :base-key "b1" :base-text committed-text}]}
                "app.db" {:files [{:path "src/app/db.clj" :content-key "d1" :line-count 1 :longest-line 9}]}}})

(def ^:private viewing
  "Changes is on, and both pages' text is here."
  (assoc ui-state/initial-state
         :snapshot snapshot
         :display-mode :code
         :active-layers #{:changes}
         :sources {["app.core" ["c1"]] [{:path "src/app/core.clj" :text current-text}]
                   ["app.db" ["d1"]] [{:path "src/app/db.clj" :text "(ns app.db)"}]}))

(deftest a-changed-page-with-changes-on-is-offered
  (is (committed-view/offered? viewing "app.core"))
  (is (not (committed-view/offered? viewing "app.db")) "nothing changed there")
  (is (not (committed-view/offered? (assoc viewing :active-layers #{:folder}) "app.core")) "only with Changes on")
  (is (not (committed-view/offered? (assoc viewing :display-mode :names) "app.core")) "only while pages show code")
  (is (not (committed-view/offered? (assoc viewing :sources {}) "app.core")) "only once its text is here")
  (is (not (committed-view/offered? (assoc viewing :editing {:namespace-id "app.core"}) "app.core"))
      "never the page being edited"))

(deftest the-keys-pick-the-page-under-the-pointer
  (is (= "app.core" (committed-view/wanted-page viewing "app.core" true)))
  (is (nil? (committed-view/wanted-page viewing "app.core" false)) "it lets go when the keys come up")
  (is (nil? (committed-view/wanted-page viewing "app.db" true)))
  (let [shown (committed-view/showing viewing "app.core")]
    (is (= "app.core" (committed-view/wanted-page shown nil true))
        "off any page, the page shown stays, since it may have shrunk from under the pointer")
    (is (nil? (committed-view/wanted-page shown "app.db" true)) "another page lets it go")))

(deftest showing-a-page-as-committed-measures-it
  (let [{:keys [namespace-id view files]} (:committed-view (committed-view/showing viewing "app.core"))]
    (is (= "app.core" namespace-id))
    (is (= :committed view) "new code hides by default")
    (is (= 4 (get-in files ["src/app/core.clj" :line-count])) "the committed file's four lines"))
  (is (nil? (:committed-view (committed-view/showing viewing "app.db"))))
  (is (nil? (:committed-view (committed-view/showing (committed-view/showing viewing "app.core") nil)))))

(deftest new-code-can-stay-in-view
  (let [{:keys [state effects]} (ui-state/handle (committed-view/showing viewing "app.core")
                                                 [:toggle-committed-hides-new])]
    (is (false? (:committed-hides-new? state)))
    (is (= [[:send {:type :view/save-preference :key :committed-hides-new? :value false}]] effects))
    (is (= :committed-and-new (get-in state [:committed-view :view])) "the page shown takes the new view at once")
    (is (= 7 (get-in state [:committed-view :files "src/app/core.clj" :line-count]))
        "the old lines and, after each stretch's, its new ones")))

(defn- toggled [state]
  (ui-state/handle state [:toggle-side-by-side {:path "src/app/core.clj" :line 2}]))

(def ^:private pointing-at-core
  (assoc viewing :hovered-id "app.core"))

(deftest the-keys-put-a-changed-page-side-by-side-and-back
  (let [{:keys [state effects]} (toggled pointing-at-core)]
    (is (= #{"app.core"} (:side-by-side state)))
    (is (= [[:keep-in-view {:namespace-id "app.core" :path "src/app/core.clj" :line 2}]] effects))
    (is (= #{} (:side-by-side (:state (toggled state))))))
  (testing "as the held keys show it, off its shrunken edge too"
    (let [held (assoc (committed-view/showing viewing "app.core") :hovered-id nil)
          {:keys [state]} (toggled held)]
      (is (= #{"app.core"} (:side-by-side state)))
      (is (nil? (:committed-view state)))))
  (is (= #{} (:side-by-side (:state (toggled (assoc viewing :hovered-id "app.db"))))) "nothing changed there")
  (is (= #{} (:side-by-side (:state (toggled viewing)))) "no page is under the pointer"))

(deftest a-page-side-by-side-compares-both-versions
  (let [side-by-side (:state (toggled pointing-at-core))]
    (is (nil? (committed-view/compared viewing)) "nothing to work out while no page is")
    (is (= {"app.core" {:own-side :new :versions [["c1" "b1" nil]] :text-here? true}} (committed-view/compared side-by-side)))
    (is (= [[committed-text current-text]] (map (juxt :old :new) (committed-view/both-versions side-by-side "app.core"))))
    (is (not= (committed-view/compared side-by-side)
              (committed-view/compared (assoc-in side-by-side [:buffers "src/app/core.clj" :lines] ["(ns app.core)"])))
        "unsaved text is compared too")
    (is (nil? (committed-view/wanted-page side-by-side "app.core" true)) "the held keys leave it alone")
    (is (false? (get-in (committed-view/compared (assoc side-by-side :sources {})) ["app.core" :text-here?]))
        "it stays while new text is on its way")
    (is (= {} (committed-view/compared (assoc side-by-side :active-layers #{}))) "it goes with Changes off")
    (is (= {} (committed-view/compared (assoc side-by-side :editing {:namespace-id "app.core"})))
        "and while the page is edited")))

(def ^:private earlier-text
  "(ns app.core)\n(start)\n")

(def ^:private viewing-earlier
  "At a commit, with the pointer over core, whose text now isn't here yet.
  Its page has since gained a file, db is the same, and log is gone."
  (assoc viewing
         :hovered-id "app.core"
         :active-layers #{}
         :snapshot {:id "abc" :namespaces {"app.core" {:files [{:path "src/app/core.clj" :content-key "a1"}]}
                                           "app.db" (get-in snapshot [:namespaces "app.db"])
                                           "app.log" {:files [{:path "src/app/log.clj" :content-key "l1"}]}}}
         :working-snapshot (update-in snapshot [:namespaces "app.core" :files] conj
                                      {:path "src/app/core.cljs" :content-key "s1"})
         :sources {["app.core" ["a1"]] [{:path "src/app/core.clj" :text earlier-text}]}))

(deftest a-page-of-an-earlier-commit-stands-beside-itself-now
  (let [{:keys [state effects]} (toggled viewing-earlier)
        text-arrived (assoc-in state [:sources ["app.core" ["c1" "s1"]]]
                               [{:path "src/app/core.clj" :text current-text} {:path "src/app/core.cljs" :text "(ns app.core)"}])]
    (testing "without the Changes layer, asking for the text now"
      (is (= #{"app.core"} (:side-by-side state)))
      (is (= [[:working-tree [{:namespace-id "app.core" :source-key ["app.core" ["c1" "s1"]]}]]]
             (for [[effect-kind message] effects :when (= :send effect-kind)] ((juxt :snapshot-id :namespaces) message))))
      (is (= {"app.core" {:own-side :old :versions [["a1" "c1" nil] [nil "s1" nil]] :text-here? false}}
             (committed-view/compared state))))
    (testing "each file is paired by path, one it lacked then being empty"
      (is (true? (get-in (committed-view/compared text-arrived) ["app.core" :text-here?])))
      (is (= [["src/app/core.clj" earlier-text current-text] ["src/app/core.cljs" "" "(ns app.core)"]]
             (map (juxt :path :old :new) (committed-view/both-versions text-arrived "app.core")))))
    (is (= #{} (:side-by-side (:state (toggled state)))))
    (is (nil? (committed-view/wanted-page viewing-earlier "app.core" true)) "the held keys show nothing there"))
  (testing "a page's only file is compared with itself wherever it stood"
    (let [moved (-> viewing-earlier
                    (assoc-in [:snapshot :namespaces "app.core" :files 0 :path] "old/core.clj")
                    (assoc-in [:working-snapshot :namespaces "app.core" :files] [{:path "src/app/core.clj" :content-key "c1"}])
                    (assoc :sources {["app.core" ["a1"]] [{:path "old/core.clj" :text earlier-text}]
                                     ["app.core" ["c1"]] [{:path "src/app/core.clj" :text current-text}]}))]
      (is (= [["old/core.clj" earlier-text current-text]]
             (map (juxt :path :old :new) (committed-view/both-versions moved "app.core"))))))
  (testing "a page that is the same now, or gone, says so"
    (doseq [[namespace-id notice] {"app.db" "This page is the same now."
                                   "app.log" "This page is no longer in the code."}
            :let [{:keys [state]} (toggled (assoc viewing-earlier :hovered-id namespace-id))]]
      (is (= [notice] (:notices state)))
      (is (= #{} (:side-by-side state))))))

(deftest the-committed-page-keeps-its-columns-and-corner
  (let [character-width 0.6
        files (get-in snapshot [:namespaces "app.core" :files])
        geometry (page/geometry files character-width)
        visuals {"app.core" {:files files :geometry geometry}}
        committed (:committed-view (committed-view/showing viewing "app.core"))
        {shaped-geometry :geometry :keys [base-size committed?] :as shaped}
        (get (scene/shaped-as-committed visuals committed character-width) "app.core")]
    (is committed?)
    (is (= 4 (:line-count (first (:files shaped)))))
    (is (= (:columns geometry) (:columns shaped-geometry)))
    (is (= [(:width geometry) (:height geometry)] base-size) "it grows or shrinks from where its corner stood")
    (is (< (:height shaped-geometry) (:height geometry)) "four lines take less room than five")))
