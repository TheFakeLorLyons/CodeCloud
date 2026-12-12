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
  "A state with the Changes layer on and both pages' text here."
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
        "the old lines and, after each stretch's, its new ones"))
  (testing "the choice comes back with the host's preferences"
    (is (false? (:committed-hides-new? (:state (ui-state/handle ui-state/initial-state
                                                                [:host {:type :host/init :committed-hides-new? false}])))))
    (is (true? (:committed-hides-new? (:state (ui-state/handle ui-state/initial-state [:host {:type :host/init}])))))))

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
