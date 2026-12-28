(ns codecloud.model.makers-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.makers :as makers]))

(def ^:private places
  {:runner-path "/code/runners/blender.py" :folder "/project" :script-path "/project/scene.py" :model-path "/kept/model.glb"})

(deftest a-model-file-needs-no-maker
  (is (makers/model-file? "made/Boat.GLB"))
  (is (makers/model-file? "boat.gltf"))
  (is (not (makers/model-file? "scene.py"))))

(deftest blender-makes-models-of-python-scripts
  (let [blender (makers/maker-of {:file "scene.py"})]
    (is (= "Blender" (:maker-name blender)))
    (is (= ["blender" "--background" "--factory-startup" "--threads" "2" "--python" "/code/runners/blender.py" "--"
            "/project" "/project/scene.py" "/kept/model.glb"]
           (makers/command blender places)))))

(deftest a-save-is-news-when-the-last-build-lacks-it
  (let [times {"scene.py" 5 "tower.py" 5 "data/heights.json" 5 "notes.md" 5 "parts/roof.py" 5 "other.py" 5}
        news-after (fn [answer]
                     (into #{} (filter #(makers/news? "scene.py" (makers/after-build nil answer) % times)) (keys times)))]
    (testing "going by the time each file had when it was read"
      (is (= #{"other.py"} (news-after {:read {"scene.py" 5 "tower.py" 5 "data/heights.json" 5}})))
      (is (= #{"tower.py" "data/heights.json" "other.py"}
             (news-after {:read {"scene.py" 5 "tower.py" 4 "data/heights.json" nil}}))))
    (testing "or by any save when the program doesn't tell the times"
      (is (= #{"scene.py" "tower.py" "data/heights.json" "other.py"}
             (news-after {:read ["scene.py" "tower.py" "data/heights.json"]}))))
    (testing "a build that failed may have missed code in any folder below"
      (is (= #{"other.py" "parts/roof.py"} (news-after {:read {"scene.py" 5 "tower.py" 5} :problem "No roof"}))))
    (testing "a file that is gone is news once"
      (is (makers/news? "scene.py" (makers/after-build nil {:read {"gone.json" 5}}) "gone.json" times)))))

(deftest a-failed-build-keeps-what-the-one-before-it-read
  (let [first-build (makers/after-build nil {:read {"scene.py" 5 "heights.json" 5}})
        failed (makers/after-build first-build {:read {"scene.py" 6} :problem "No roof" :path "roof.py"})]
    (is (= {"scene.py" 6 "heights.json" 5 "roof.py" nil} (:times-read failed)))
    (is (= {"scene.py" 7} (:times-read (makers/after-build failed {:read {"scene.py" 7}}))))))

(deftest a-cloud-file-can-name-its-own-maker
  (let [maker (makers/maker-of {:file "scene.py" :run ["node" "tools/build.mjs"]})]
    (is (= ["node" "tools/build.mjs" "/project" "/project/scene.py" "/kept/model.glb"] (makers/command maker places)))
    (testing "and an unknown file has none"
      (is (nil? (makers/maker-of {:file "scene.tscn"}))))))
