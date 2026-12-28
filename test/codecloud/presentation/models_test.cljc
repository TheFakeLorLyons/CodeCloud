(ns codecloud.presentation.models-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.models :as models]))

(def ^:private parts
  "As a scene of a sea and a tower, made with helpers in shapes.py."
  [{:name "sea"
    :made-by ["shapes.py:86" "sea.py:18" "scene.py:10"]
    :shaped-by ["scene.py:8-12" "sea.py:17-18" "shapes.py:70-109" "sea.py:9-14"]}
   {:name "band"
    :made-by ["shapes.py:26" "tower.py:9" "scene.py:12"]
    :shaped-by ["scene.py:8-12" "tower.py:7-16" "shapes.py:25-30"]}
   {:name "band"
    :made-by ["shapes.py:26" "tower.py:9" "scene.py:12"]
    :shaped-by ["scene.py:8-12" "tower.py:7-16" "shapes.py:25-30"]}
   {:name "lamp"
    :made-by ["shapes.py:26" "tower.py:14" "scene.py:12"]
    :shaped-by ["scene.py:8-12" "tower.py:7-16" "shapes.py:25-30"]}
   {:name "drawn by hand" :made-by [] :shaped-by []}])

(deftest notes-name-places
  (is (= {:path "src/tower.py" :line 14 :end-line 14} (models/place "src/tower.py:14")))
  (is (= {:path "a b:c.py" :line 7 :end-line 15} (models/place "a b:c.py:7-15")))
  (is (nil? (models/place "tower.py")))
  (is (nil? (models/place nil))))

(deftest parts-that-share-a-name-are-numbered
  (is (= ["sea" "band" "band (2)" "lamp" "drawn by hand"] (map :name (models/uniquely-named parts)))))

(deftest the-telling-line-is-not-a-helpers
  (let [told (into {} (map (juxt :name :place)) (models/with-places parts))]
    (is (= {:path "tower.py" :line 14 :end-line 14} (told "lamp")) "shapes.py:26 made three parts")
    (is (= {:path "sea.py" :line 18 :end-line 18} (told "sea")) "shapes.py:86 made only the sea, but its file made them all")
    (is (nil? (told "drawn by hand"))))
  (is (= [5] (map (comp :line :place) (models/with-places [{:made-by ["scene.py:5" "scene.py:9"]}])))
      "in a script by itself, the innermost line"))

(deftest a-line-lights-what-it-made
  (let [lit (fn [path line] (models/parts-of-line (models/uniquely-named parts) {:path path :line line}))]
    (is (= #{"band" "band (2)"} (lit "tower.py" 9)))
    (is (= #{"band" "band (2)" "lamp"} (lit "shapes.py" 26)))
    (testing "or what the smallest function around it helped to make"
      (is (= #{"sea"} (lit "sea.py" 12)))
      (is (= #{"band" "band (2)" "lamp"} (lit "tower.py" 12))))
    (is (= #{} (lit "sea.py" 2)) "an import made nothing")
    (is (= #{} (lit "README.md" 9)))))

(deftest a-wide-flat-part-is-the-ground
  (let [sea [[-300 -2 -300] [300 2 300]]
        tower [[-13 0 -13] [13 65 13]]
        rock [[-50 -5 -40] [-40 5 -30]]
        ground? (models/ground-test [sea tower rock])]
    (is (ground? sea))
    (is (not (ground? tower)))
    (is (not (ground? rock)))
    (testing "but not without anything on it, or when it is no wider than a table"
      (is (not ((models/ground-test [sea]) sea)))
      (is (not ((models/ground-test [[[-20 0 -20] [20 1 20]] tower]) [[-20 0 -20] [20 1 20]]))))))

(def ^:private tower-box
  "In meters."
  [[-1 0 -2] [1 7 2]])

(deftest models-stand-before-the-cloud
  (let [cloud [[-100 -40 -10] [140 60 30]]
        {[x y z scale] "a"} (models/seats [{:id "a" :box tower-box}] cloud)]
    (is (== 10 scale) "ten lines of code to the meter")
    (is (== 20 x) "in the middle of the cloud")
    (is (< y -40) "below its lowest page")
    (is (< 30 (- z 20)) "with all of itself before the nearest one")
    (testing "side by side when there are more"
      (let [{[left-x] "a" [right-x] "b"} (models/seats [{:id "a" :box tower-box} {:id "b" :box tower-box}] cloud)]
        (is (< (+ left-x 10) (- right-x 10)))
        (is (== 40 (+ left-x right-x)) "around the same middle")))
    (testing "and one around the cloud has it in its own middle"
      (let [{[x _ z] "hills"} (models/seats [{:id "hills" :box tower-box :around? true}] cloud)]
        (is (== 20 x))
        (is (== 10 z))))))

(deftest a-model-is-as-large-as-its-cloud-calls-for
  (let [cloud (fn [width height] [[0 0 0] [width height 100]])
        scale-in (fn [model cloud-box] (peek (get (models/seats [(merge {:id "a" :box tower-box} model)] cloud-box) "a")))
        tall-in (fn [cloud-box] (* 7 (scale-in {} cloud-box)))]
    (is (< 600 (tall-in (cloud 5000 3000)) 901) "about a third of a cloud that would dwarf it")
    (is (== (tall-in (cloud 5000 3000)) (tall-in (cloud 5100 3050))) "and the same as the cloud grows a little")
    (is (== 10 (scale-in {} (cloud 0 0))) "ten lines to the meter where there is no code")
    (is (== 3 (scale-in {:scale 3} (cloud 5000 3000))) "or what the cloud file says")
    (testing "one around the cloud is wider than the cloud"
      (is (< 5000 (* 4 (scale-in {:around? true} (cloud 5000 3000))))))))
