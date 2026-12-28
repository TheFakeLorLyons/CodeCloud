(ns codecloud.presentation.choices-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.choices :as choices]))

(defn- change-to [words]
  [{:file "a.clj" :old "1" :new words}])

(def ^:private cards
  [{:title "Two" :kind :typo :change (change-to "2")}
   {:title "Instead" :kind :bug :change (change-to "2") :options [:accept {:label "Three" :change (change-to "3")} :reject]}
   {:title "Where to" :options [{:label "Back" :go "Two"} {:label "Later"}]}
   {:title "Only words"}])

(defn- at
  "On a slide, with {title picked} answers."
  [slide answers & [more]]
  {:tour (merge {:cards cards :slide slide :answers (update-vals answers #(hash-map :picked %))} more)})

(defn- events [state]
  (map (juxt :label :event) (choices/buttons state)))

(deftest a-change-can-be-accepted-modified-or-rejected
  (is (= [["Accept" [:pick ["Two"] :accept]] ["Modify" [:modify]] ["Reject" [:pick ["Two"] :reject]]]
         (events (at 1 {}))
         (events (at 1 {} {:trying nil}))))
  (testing "one without a change can only be passed"
    (is (= [["Next" [:step-slide 1]]] (events (assoc-in (at 4 {}) [:tour :cards] (conj cards {:title "Last"})))))
    (is (= [["All slides" [:go-to-slide 0]]] (events (at 4 {}))))))

(deftest after-a-choice-the-buttons-go-on-from-there
  (is (= [["Next" [:step-slide 1]] ["Modify" [:modify]] ["Undo" [:undo-picks ["Two"]]]]
         (events (at 1 {"Two" :accept}))))
  (is (= ["Next" "Undo"] (map :label (choices/buttons (at 1 {"Two" :reject})))) "nothing was made to go on with")
  (is (= ["All slides" [:go-to-slide 0]]
         (first (events (assoc-in (at 3 {"Where to" "Later"}) [:tour :cards] (subvec cards 0 3)))))
      "from the last slide, to the first"))

(deftest an-option-shows-its-change-before-making-it
  (is (= [["Accept" [:pick ["Instead"] :accept]] ["Three" [:try-option "Three"]] ["Reject" [:pick ["Instead"] :reject]]]
         (events (at 2 {}))))
  (let [trying (at 2 {} {:trying "Three"})]
    (is (= [["Accept" [:try-option :accept]] ["Three" [:pick ["Instead"] "Three"]] ["Reject" [:pick ["Instead"] :reject]]]
           (events trying)))
    (is (= [:accept :trying :reject] (map :look (choices/buttons trying))))
    (is (= (change-to "3") (:change (choices/proposal trying (cards 1))))))
  (is (= (change-to "3") (:change (choices/proposal (at 2 {"Instead" "Three"}) (cards 1))))))

(deftest an-option-can-go-to-a-slide
  (is (= [["Back" [:pick ["Where to"] "Back"]] ["Later" [:pick ["Where to"] "Later"]]]
         (events (at 3 {})) (events (at 3 {"Where to" "Back"})))
      "and another can be picked on the way back"))

(deftest cards-tell-how-they-stand
  (let [standings (fn [answers] (map #(choices/standing (at 0 answers) %) cards))]
    (is (= [:open :open :open nil] (standings {})))
    (is (= [:accepted :changed :picked nil] (standings {"Two" :accept "Instead" :modify "Where to" "Later"})))
    (is (= [:rejected :picked :open nil] (standings {"Two" :reject "Instead" "Three"})))))

(deftest many-are-picked-on-the-first-slide
  (let [{:keys [kinds open acceptable]} (choices/many (at 0 {}))]
    (is (= [[nil ["Two" "Instead"]] [:typo ["Two"]] [:bug ["Instead"]]] (map (juxt :kind :titles) kinds)))
    (is (= [3 #{"Two" "Instead"}] [open acceptable])))
  (testing "a kind is offered unless every card is of it"
    (let [kinds-of (fn [cards] (map :kind (:kinds (choices/many {:tour {:cards cards :slide 0}}))))]
      (is (= [nil :typo] (kinds-of [(cards 0) (dissoc (cards 1) :kind)])))
      (is (= [nil] (kinds-of [(cards 0) (assoc (cards 1) :kind :typo)])))))
  (testing "a sketch is accepted on its own slide only"
    (is (= [[nil ["Instead"]]] (map (juxt :kind :titles) (:kinds (choices/many (at 0 {} {:cards (assoc-in cards [0 :kind] :sketch)})))))))
  (testing "those chosen are accepted while open, and undone after"
    (let [{:keys [to-accept to-undo kinds]} (choices/many (at 0 {"Two" :accept} {:chosen #{"Two" "Instead"}}))]
      (is (= [["Instead"] ["Two"]] [to-accept to-undo]))
      (is (every? :chosen? kinds))))
  (is (nil? (choices/many {:tour {:cards (subvec cards 2)}})) "not in a tour without changes"))
