(ns codecloud.presentation.slide-view-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.presentation.slide-view :as slide-view]
            [codecloud.presentation.ui-state :as ui-state]))

(def ^:private in-cloud
  (delay (reduce (fn [state event] (:state (ui-state/handle state event)))
                 ui-state/initial-state
                 [[:host {:type :host/snapshot :snapshot (fixtures/snapshot-of fixtures/orchard-root)}]
                  [:host {:type :host/views :models [{:file "scene.py"}]}]])))

(defn- on-slide [view & events]
  (reduce (fn [state event] (:state (ui-state/handle state event)))
          @in-cloud
          (concat events [[:host {:type :host/tour :path "a.tour.edn" :tour {:title "T" :cards [{:title "One" :view view}]}}]
                          [:step-slide 1]])))

(defn- wanted [view & events]
  (slide-view/wanted (apply on-slide view events)))

(deftest a-slide-shows-a-model-of-the-cloud
  (let [window-id (:id (first (:windows @in-cloud)))]
    (is (= {:window-id window-id :show #{} :light #{"lamp"}} (wanted {:model "scene.py" :light ["lamp"]})) "all of it, unless told")
    (is (= #{"lamp" "gallery"} (:show (wanted {:model "scene.py" :show ['gallery] :light ["lamp"]}))) "and what is lit always shows")
    (is (= "scene.py is hidden in the cloud." (:note (wanted {:model "scene.py"} [:toggle-window-shown window-id]))))
    (is (= "other.py isn't among the models of this cloud. The cloud file lists them under :models." (:note (wanted {:model "other.py"}))))))

(deftest a-slide-shows-pages
  (let [{:keys [page-ids lit-id]} (wanted {:file "src/orchard/harvest.clj"})]
    (is (= "orchard.harvest" lit-id))
    (is (contains? page-ids "orchard.harvest"))
    (is (contains? page-ids "orchard.util") "with those it is tied to"))
  (is (= #{"orchard.core-test" "orchard.trees-test" "orchard.util-test"} (:page-ids (wanted {:folder "test/orchard"}))))
  (is (= "src/orchard/harvest.clj is hidden in the cloud." (:note (wanted {:file "src/orchard/harvest.clj"} [:hide-page "orchard.harvest"]))))
  (is (= "gone.clj isn't in the cloud." (:note (wanted {:file "gone.clj"}))))
  (is (= "The cloud shows nothing in gone." (:note (wanted {:folder "gone"})))))

(deftest a-slide-leads-to-its-view-in-the-cloud
  (let [window-id (:id (first (:windows @in-cloud)))
        go (fn [view] (ui-state/handle (on-slide view) [:go-to-view]))
        {:keys [state effects]} (go {:model "scene.py" :light ["lamp"]})]
    (is (= [nil {:window-id window-id :name "lamp"}] ((juxt :tour :chosen-part) state)) "a part stays lit")
    (is (nil? (:chosen-part (:state (go {:folder "test/orchard"})))))
    (is (= [:look-as-slide :note-return] (filter #{:look-as-slide :note-return} (map first effects)))
        "and the trail goes from the slide to where that is")))

(deftest the-page-is-set-apart
  (let [state (on-slide {:file "src/orchard/harvest.clj"} [:click-namespace "orchard.core"] [:hover "orchard.util"])]
    (is (= ["orchard.harvest" nil] ((juxt :focused-id :hovered-id) (slide-view/as-seen state))))
    (testing "and only on the slide"
      (let [first-slide (:state (ui-state/handle state [:go-to-slide 0]))]
        (is (nil? (slide-view/wanted first-slide)))
        (is (= first-slide (slide-view/as-seen first-slide)))))))
