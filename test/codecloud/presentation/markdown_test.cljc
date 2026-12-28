(ns codecloud.presentation.markdown-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.markdown :as markdown]))

(deftest blocks-read-as-agents-write-them
  (is (= [{:kind :heading :level 2 :text "Where it starts"}
          {:kind :paragraph :text "One line\nand the next"}
          {:kind :list :ordered? false :start nil
           :items [[{:kind :paragraph :text "first"}]
                   [{:kind :paragraph :text "second"}
                    {:kind :list :ordered? false :start nil :items [[{:kind :paragraph :text "inner"}]]}]]}
          {:kind :list :ordered? true :start 3 :items [[{:kind :paragraph :text "three"}] [{:kind :paragraph :text "four"}]]}
          {:kind :code :language "clojure" :text "(+ 1 2)"}
          {:kind :quote :blocks [{:kind :paragraph :text "said\ntwice"}]}
          {:kind :rule}]
         (markdown/read-blocks (str "## Where it starts\n\nOne line\nand the next\n\n- first\n- second\n  - inner\n\n"
                                    "3. three\n4. four\n\n```clojure\n(+ 1 2)\n```\n\n> said\n> twice\n\n---"))))
  (testing "a list right under a paragraph, and a line continuing an item"
    (is (= [{:kind :paragraph :text "Steps:"}
            {:kind :list :ordered? false :start nil :items [[{:kind :paragraph :text "one\ncontinued"}] [{:kind :paragraph :text "two"}]]}]
           (markdown/read-blocks "Steps:\n- one\ncontinued\n- two"))))
  (testing "code inside a list item"
    (is (= [{:kind :list :ordered? true :start 1
             :items [[{:kind :paragraph :text "Run:"} {:kind :code :language "sh" :text "make"}]]}]
           (markdown/read-blocks "1. Run:\n   ```sh\n   make\n   ```"))))
  (testing "a fence still open while the reply streams"
    (is (= [{:kind :paragraph :text "So:"} {:kind :code :language nil :text "(unfinished\n  form"}]
           (markdown/read-blocks "So:\n```\n(unfinished\n  form"))))
  (testing "a table, its rows as wide as its header"
    (is (= [{:kind :table :alignments ["left" "right"] :header ["Name" "Line"] :rows [["plant" "6"] ["grow" ""]]}]
           (markdown/read-blocks "| Name | Line |\n|:-----|-----:|\n| plant | 6 |\n| grow |")))))

(deftest inline-marks-become-hiccup
  (is (= [[:p "See " [:code "plant"] " at src/core.clj:12, "
           [:strong "then"] " " [:em "more"] "."]]
         (markdown/hiccup "See `plant` at src/core.clj:12, **then** *more*." {})))
  (is (= [[:p [:strong "bold " [:code "code"] " inside"] " and " [:del "old"]]]
         (markdown/hiccup "**bold `code` inside** and ~~old~~" {})))
  (is (= [[:p "one" [:br] "two"]] (markdown/hiccup "one\ntwo" {})) "a line break stays")
  (is (= [[:p "keep my_var_name and *not em*"]] (markdown/hiccup "keep my_var_name and \\*not em\\*" {}))
      "an underscore inside a word and an escaped star mark nothing"))

(deftest only-web-pages-are-linked
  (let [address "https://example.com/a"]
    (is (= [[:p [:a {:href address :target "_blank" :rel "noopener noreferrer" :title address} "docs"]]]
           (markdown/hiccup "[docs](https://example.com/a)" {})))
    (is (= [[:p "at " [:a {:href "https://example.com/x" :target "_blank" :rel "noopener noreferrer" :title "https://example.com/x"}
                       "https://example.com/x"] "."]]
           (markdown/hiccup "at https://example.com/x." {}))
        "a bare address, without the stop after it"))
  (is (= [[:p [:span {:title "javascript:void"} "click"]]] (markdown/hiccup "[click](javascript:void)" {}))
      "any other link shows its words alone")
  (is (= [[:p "<b>bold</b> & <script>x</script>"]] (markdown/hiccup "<b>bold</b> & <script>x</script>" {}))
      "markup stays text"))

(deftest blocks-become-hiccup
  (is (= [[:h3.md-heading "Title"] [:h4.md-heading "Small"]] (markdown/hiccup "## Title\n#### Small" {})))
  (is (= [[:ul {} [:li "one"] [:li "two"]] [:ol {:start 3} [:li "three"]]]
         (markdown/hiccup "- one\n- two\n\n3. three" {})))
  (is (= [[:ul {} [:li [:p "Run:"] [:pre.md-code {:data-language "sh"} [:code "make"]]]]]
         (markdown/hiccup "- Run:\n  ```sh\n  make\n  ```" {}))
      "an item holding more than a paragraph keeps its blocks")
  (is (= [[:div.md-table
           [:table
            [:thead [:tr [:th {:style {"text-align" "left"}} "Name"] [:th {} "Line"]]]
            [:tbody [:tr [:td {:style {"text-align" "left"}} [:code "plant"]] [:td {} "6"]]]]]]
         (markdown/hiccup "| Name | Line |\n|:--|--|\n| `plant` | 6 |" {})))
  (is (= [[:blockquote [:p "quoted"]] [:hr]] (markdown/hiccup "> quoted\n\n***" {}))))

(deftest documents-keep-their-headings-and-pictures
  (let [rendered (markdown/hiccup "# Title\n\nOne line\nand the next.\n\n![A plot](plots/one.png)\n\n#### Small"
                              {:document? true :image-source #(str "base/" %)})]
    (is (= [:h1.md-heading "Title"] (first rendered)))
    (is (= [:p "One line and the next."] (second rendered)) "a line break inside a paragraph reads as a space")
    (is (= [:p [:img {:src "base/plots/one.png" :alt "A plot" :loading "lazy"}]] (nth rendered 2)))
    (is (= [:h4.md-heading "Small"] (nth rendered 3))))
  (testing "without an image source an image mark is no image, as in what an agent says"
    (is (= [:p "!" [:span {:title "plots/one.png"} "A plot"]] (first (markdown/hiccup "![A plot](plots/one.png)" {})))))
  (testing "an image source that finds nothing leaves the picture's words"
    (is (= [:p "A plot"] (first (markdown/hiccup "![A plot](missing.png)" {:document? true :image-source (fn [_] nil)})))))
  (testing "without :document? headings stay small"
    (is (= :h3.md-heading (ffirst (markdown/hiccup "# Title" {}))))))
