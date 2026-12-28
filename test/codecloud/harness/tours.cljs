(ns codecloud.harness.tours
  "Tours in the harness, named in tours= by their paths in this
  repository. Leaving a slide only marks the files as saved."
  (:require [clojure.string :as string]
            [codecloud.harness.codebase :as codebase]
            [codecloud.harness.common :as common]
            [codecloud.model.tour :as tour]
            [codecloud.model.uncommitted :as uncommitted]))

(defn tours-message []
  {:type :host/tours
   :paths (into [] (remove string/blank?) (string/split (or (common/query-parameter "tours") "") #","))})

(defonce given-tour (atom nil))

(defn- give-tour! [path text deliver!]
  (let [{given :tour :as reading} (tour/read-tour text)]
    (reset! given-tour {:path path :cards (:cards given) :answers {} :made {}})
    (deliver! (assoc reading :type :host/tour :path path))))

(defmethod common/answer! :view/open-tour [_bundle {:keys [path]} deliver!]
  (-> (js/fetch (str "../" path))
      (.then (fn [^js response] (.text response)))
      (.then #(give-tour! path % deliver!))))

(defmethod common/answer! :view/new-tour [_bundle {:keys [path]} deliver!]
  (deliver! (assoc (tour/read-tour (tour/starter "A new tour" path)) :type :host/tour :path "tours/a-new-tour.tour.edn")))

(defmethod common/answer! :view/add-to-tour [_bundle {:keys [card]} _deliver!]
  (common/show-toast! (str "VS Code asks which tour gets the slide “" (:title card) "” here.")))

;; What is picked and said on the cards

(defn- decided [title]
  (let [{:keys [cards answers]} @given-tour]
    (tour/decision (tour/card-called cards title) (get-in answers [title :picked]))))

(defn- texts-of-change [bundle {:keys [change]}]
  (codebase/texts-now bundle (map :file change)))

(defmethod common/answer! :view/review-changes [bundle {:keys [paths]} deliver!]
  (let [files (uncommitted/changed-files (codebase/working-snapshot bundle) paths)
        {:keys [text]} (uncommitted/review files (codebase/texts-now bundle (map :path files)) nil)]
    (give-tour! uncommitted/tour-path text deliver!)))

(defn answers-message []
  (assoc (select-keys @given-tour [:path :answers :made]) :type :host/answers))

(defn- tell-choices!
  "The view has the file it is `typing` in already."
  [deliver! changes typing]
  (doseq [path (distinct (map :file (apply concat changes)))]
    (deliver! (if (= path (:path typing))
                {:type :host/edited :path path :revision (:revision typing) :content-key "picked" :dirty? true}
                {:type :host/document :path path :text (get @codebase/edited-texts path) :epoch 1 :content-key "picked" :dirty? true})))
  (deliver! (answers-message)))

(defn- change-texts!
  "`result` is from codecloud.model.change. Returns whether it worked."
  [{:keys [texts problem]} deliver!]
  (if problem
    (deliver! {:type :host/notice :message problem})
    (swap! codebase/edited-texts merge texts))
  (nil? problem))

(defmethod common/answer! :view/pick [bundle {:keys [titles picked typing]} deliver!]
  (doseq [title titles
          :when (nil? (decided title))
          :let [card (tour/card-called (:cards @given-tour) title)
                brought (tour/picking card picked (texts-of-change bundle (tour/decision card picked)))]]
    (when (change-texts! brought deliver!)
      (swap! given-tour tour/with-pick title picked brought)))
  (tell-choices! deliver! (keep (comp :change decided) titles) typing))

(defmethod common/answer! :view/undo-picks [bundle {:keys [titles]} deliver!]
  (let [changes (into [] (keep (comp :change decided)) titles)]
    (doseq [title titles
            :let [{:keys [cards] :as given} @given-tour]]
      (when (change-texts! (tour/undoing given (tour/card-called cards title) (texts-of-change bundle (decided title))) deliver!)
        (swap! given-tour tour/without-picks [title])))
    (tell-choices! deliver! changes nil)))

(defmethod common/answer! :view/say [_bundle {:keys [title text after]} deliver!]
  (swap! given-tour tour/with-said title text after)
  (deliver! (answers-message)))

(defmethod common/answer! :view/leave-slide [_bundle _message deliver!]
  (doseq [path (keys @codebase/edited-texts)]
    (deliver! {:type :host/dirty :path path :dirty? false})))
