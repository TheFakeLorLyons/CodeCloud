(ns codecloud.presentation.editor-features-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.editor-features :as editor-features]))

(deftest which-files-read-through-the-editor
  (is (editor-features/reads-through-editor? :java))
  (is (not (editor-features/reads-through-editor? :clojure)))
  (is (not (editor-features/reads-through-editor? :markdown))))

(def ^:private main-path "src/app/Main.java")

(def ^:private snapshot
  {:namespaces {main-path {:files [{:path main-path :content-key "first"}]}}})

(def ^:private main-symbols
  [{:name "Main" :kind :class :line 3 :end-line 9}
   {:name "main" :kind :method :line 4 :end-line 8}])

(deftest symbols-become-definitions-for-the-content-asked-about
  (testing "symbols for the page's content become its definitions"
    (is (= [(assoc (first main-symbols) :path main-path) (assoc (second main-symbols) :path main-path)]
           (get-in (editor-features/with-editor-definitions
                     snapshot {:file-symbols {main-path {:content-key "first" :value main-symbols}}})
                   [:namespaces main-path :definitions]))))
  (testing "symbols for other content leave the page as it was"
    (is (= snapshot (editor-features/with-editor-definitions
                      snapshot {:file-symbols {main-path {:content-key "older" :value main-symbols}}})))))

(deftest answers-for-old-content-are-dropped
  (let [asked {:editor-answers {:semantic-tokens {main-path {:content-key "second"}}}}]
    (is (= asked (editor-features/take-answer asked :semantic-tokens main-path "first" [[0 0 4 :class []]])))
    (is (= [[0 0 4 :class []]]
           (editor-features/kept (editor-features/take-answer asked :semantic-tokens main-path "second" [[0 0 4 :class []]])
                                 :semantic-tokens main-path "second")))))

(deftest semantic-tokens-recolor-what-they-cover
  (testing "a token is cut where a semantic token starts and ends"
    (is (= [[[:text "new "] [:special "Greeter"] [:text "(x)"]]]
           (editor-features/with-semantic-kinds [[[:text "new Greeter(x)"]]] [[0 4 7 :class []]]))))
  (testing "a declaration colors as a definition"
    (is (= [[[:keyword "class"] [:space " "] [:definition "Main"]]]
           (editor-features/with-semantic-kinds [[[:keyword "class"] [:space " "] [:text "Main"]]]
                                                [[0 6 4 :class [:declaration]]]))))
  (testing "comments and strings keep their colors"
    (is (= [[[:comment "// Greeter"]]]
           (editor-features/with-semantic-kinds [[[:comment "// Greeter"]]] [[0 3 7 :class []]]))))
  (testing "lines without semantic tokens are kept as they are"
    (let [lines [[[:text "a"]] [[:text "b"]]]]
      (is (= lines (editor-features/with-semantic-kinds lines [[0 0 1 :variable []]]))))))

(deftest grammar-tokens-color-under-semantic-ones
  (let [plain-lines [[[:text "#"] [:space " "] [:text "hi"]]
                     [[:text "cloud"] [:space " "] [:text "Greeting"]]]
        colored (editor-features/with-syntax-kinds plain-lines [[0 0 4 :comment] [1 0 5 :special] [1 6 8 :definition]])]
    (testing "the grammar's tokens color plain text, spaces kept"
      (is (= [[[:comment "#"] [:space " "] [:comment "hi"]]
              [[:special "cloud"] [:space " "] [:definition "Greeting"]]]
             colored)))
    (testing "semantic tokens recolor what the grammar colored, yet never its comments"
      (is (= [[[:comment "#"] [:space " "] [:comment "hi"]]
              [[:special "cloud"] [:space " "] [:special "Greeting"]]]
             (editor-features/with-semantic-kinds colored [[0 2 2 :class []] [1 6 8 :class []]]))))))
