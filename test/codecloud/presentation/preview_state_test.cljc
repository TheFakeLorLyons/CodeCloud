(ns codecloud.presentation.preview-state-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.preview-state :as preview-state]))

(deftest previews-stack-and-close-with-what-opened-them
  (let [first-preview (preview-state/opened preview-state/initial {:name "plant" :hold :pointer})
        [first-id] (map :id (:stack first-preview))]
    (testing "a preview from the cloud shows alone, numbered"
      (is (= [{:name "plant" :hold :pointer :id 1}] (:stack first-preview)))
      (is (= "plant" (:name (preview-state/shown first-preview)))))
    (testing "another from the cloud takes its place"
      (is (= ["grow"] (map :name (:stack (preview-state/opened first-preview {:name "grow" :hold :pointer}))))))
    (let [nested (-> first-preview
                     (preview-state/opened {:name "normalize" :hold :inside :parent first-id})
                     (preview-state/opened {:name "clamp" :hold :pointer :parent 2}))]
      (testing "a preview opened from another stacks on it"
        (is (= ["plant" "normalize" "clamp"] (map :name (:stack nested)))))
      (testing "opening from a lower preview closes those above it"
        (is (= ["plant" "moisture"] (map :name (:stack (preview-state/opened nested {:name "moisture" :hold :pointer
                                                                                    :parent first-id}))))))
      (testing "letting go of a hold closes the lowest preview with it and all above"
        (is (= [] (:stack (preview-state/released nested :pointer))))
        (is (= ["plant"] (map :name (:stack (preview-state/released nested :inside))))))
      (testing "a hold no preview has changes nothing"
        (is (= nested (preview-state/released nested :sticky)))))))

(deftest definitions-mark-their-lines
  (testing "from the first line through the last, zero-based and the end left out"
    (is (= [2 5] (preview-state/definition-span {:line 3 :end-line 5} 40))))
  (testing "a definition without a known end reaches a screenful, inside the file"
    (is (= [38 40] (preview-state/definition-span {:line 39} 40))))
  (testing "a definition past the file's end stands on its last line"
    (is (= [39 40] (preview-state/definition-span {:line 50 :end-line 52} 40)))))

(defn- previews-of [preview]
  {:stack [preview] :next-id 2})

(defn- scrolled-view [preview lines]
  (preview-state/viewport (preview-state/shown (preview-state/scrolled (previews-of preview) lines 40 10)) 40 10))

(deftest a-preview-is-a-window-onto-its-file
  (let [short-definition {:choice {:line 3 :end-line 5}}]
    (testing "until scrolled, the window shows the definition"
      (is (= {:top 2 :rows 3} (preview-state/viewport short-definition 40 30)))
      (is (= {:top 0 :rows 12} (preview-state/viewport {:choice {:line 1 :end-line 40}} 40 12))
          "no taller than the window allows"))
    (testing "scrolled, it keeps its place inside the file and the window"
      (is (= {:top 7.5 :rows 10} (preview-state/viewport {:choice {:line 3} :top 7.5 :rows 10} 40 30)))
      (is (= {:top 30 :rows 10} (preview-state/viewport {:choice {:line 3} :top 38 :rows 10} 40 30)))
      (is (= {:top 5 :rows 8} (preview-state/viewport {:choice {:line 3} :top 5 :rows 20} 40 8))))
    (testing "scrolling down grows the window to its most rows before its lines move"
      (is (= {:top 2 :rows 7} (scrolled-view short-definition 4)))
      (is (= {:top 5 :rows 10} (scrolled-view (assoc short-definition :top 2 :rows 7) 6))))
    (testing "scrolling up grows the window upward, the definition staying in view"
      (is (= {:top 0 :rows 5} (scrolled-view short-definition -2))))
    (testing "the window stops at the file's ends and moves by parts of lines"
      (is (= {:top 0 :rows 10} (scrolled-view {:choice {:line 3} :top 1 :rows 10} -4)))
      (is (= {:top 30 :rows 10} (scrolled-view {:choice {:line 3} :top 28 :rows 10} 5)))
      (is (= {:top 4.5 :rows 10} (scrolled-view {:choice {:line 3} :top 4 :rows 10} 0.5))))
    (testing "with no preview shown, nothing scrolls"
      (is (= preview-state/initial (preview-state/scrolled preview-state/initial 3 40 10))))))
