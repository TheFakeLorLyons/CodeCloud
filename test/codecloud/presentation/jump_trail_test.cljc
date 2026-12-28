(ns codecloud.presentation.jump-trail-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.jump-trail :as jump-trail]))

(def ^:private plant {:namespace-id "orchard.core" :path "src/orchard/core.clj" :line 7 :name "plant"})
(def ^:private normalize {:namespace-id "orchard.util" :path "src/orchard/util.clj" :line 7 :name "normalize"})
(def ^:private in-normalize (assoc normalize :line 8))
(def ^:private trim {:namespace-id "orchard.text" :path "src/orchard/text.clj" :line 3 :name "trim"})

(deftest jumps-walk-back-and-forward
  (let [walked (-> jump-trail/initial
                   (jump-trail/jumped plant normalize)
                   (jump-trail/jumped in-normalize trim))]
    (testing "an empty trail has no step either way"
      (is (nil? (jump-trail/back-place jump-trail/initial)))
      (is (nil? (jump-trail/forward-place jump-trail/initial)))
      (is (= jump-trail/initial (jump-trail/stepped-back jump-trail/initial))))
    (testing "a step back returns to where the last jump left, the place clicked"
      (is (= in-normalize (jump-trail/back-place walked)))
      (is (nil? (jump-trail/forward-place walked))))
    (let [back-twice (-> walked jump-trail/stepped-back jump-trail/stepped-back)]
      (testing "steps back walk the trail to where it began"
        (is (nil? (jump-trail/back-place back-twice)))
        (is (= normalize (jump-trail/forward-place back-twice)) "a step forward takes the first jump again"))
      (testing "steps forward take the jumps again in order"
        (is (= trim (jump-trail/forward-place (jump-trail/stepped-forward back-twice))))
        (is (= walked (-> back-twice jump-trail/stepped-forward jump-trail/stepped-forward jump-trail/stepped-forward))
            "and stop at the trail's end"))
      (testing "a new jump from back along the trail drops the jumps ahead"
        (let [branched (jump-trail/jumped (jump-trail/stepped-forward back-twice) in-normalize plant)]
          (is (= [[plant normalize] [in-normalize plant]] (map (juxt :from :to) (:jumps branched))))
          (is (nil? (jump-trail/forward-place branched))))))))

(deftest go-tos-from-a-view-join-the-trail
  (let [overview {:camera {:target [0 0 0] :distance 50}}
        soil {:namespace-id "orchard.soil" :label "soil.clj"}
        orchard {:folder "src/orchard" :label "src/orchard"}
        walked (-> jump-trail/initial (jump-trail/jumped overview soil) (jump-trail/jumped soil orchard))]
    (testing "a view, a page, and a folder chain along one trail"
      (is (= soil (jump-trail/back-place walked)))
      (is (= overview (jump-trail/back-place (jump-trail/stepped-back walked))))
      (is (= orchard (jump-trail/forward-place (jump-trail/stepped-back walked)))))
    (testing "a go-to to the folder it left joins nothing"
      (is (= jump-trail/initial (jump-trail/jumped jump-trail/initial orchard (assoc orchard :label "elsewhere")))))
    (testing "a go-to from a view on a page to that page joins the trail"
      (let [on-soil {:namespace-id "orchard.soil" :view {:local [0 1 2] :distance 9}}]
        (is (= [[on-soil soil]] (map (juxt :from :to) (:jumps (jump-trail/jumped jump-trail/initial on-soil soil)))))))))

(deftest jumps-to-where-they-began-stay-off-the-trail
  (is (= jump-trail/initial (jump-trail/jumped jump-trail/initial (assoc normalize :name nil) normalize))))

(deftest a-step-to-the-place-beside-goes-along-the-trail
  (let [slide (fn [number] {:tour "a.tour.edn" :slide number :card (str "Card " number) :asides []})
        walked (-> jump-trail/initial (jump-trail/walked (slide 1) (slide 2)) (jump-trail/walked (slide 2) (slide 3)))
        back (jump-trail/walked walked (slide 3) (slide 2))]
    (is (= [2 2] [(count (:jumps walked)) (:at walked)]))
    (is (= (jump-trail/stepped-back walked) back))
    (is (= walked (jump-trail/walked back (slide 2) (slide 3))))
    (is (= [(slide 2) (slide 4)] ((juxt :from :to) (peek (:jumps (jump-trail/walked back (slide 2) (slide 4)))))))))

(deftest a-long-trail-lets-its-oldest-jumps-go
  (let [long-trail (reduce (fn [trail line] (jump-trail/jumped trail (assoc plant :line line) normalize))
                           jump-trail/initial
                           (range 1 130))]
    (is (= 100 (count (:jumps long-trail))))
    (is (= 100 (:at long-trail)))
    (is (= 30 (get-in long-trail [:jumps 0 :from :line])) "the jumps kept are the latest")))
