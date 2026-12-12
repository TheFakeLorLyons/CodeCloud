(ns ^:serial codecloud.languages.catalog-test
  "Marked serial for the JVM runner: these tests teach the catalog editor
  languages, which other namespaces read."
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.ignore :as ignore]))

(def ^:private zig
  {:id "zig" :label "Zig" :extensions ["zig"] :file-names [] :line-comment "//"})

(def ^:private makefile
  {:id "makefile" :label "Makefile" :extensions [] :file-names ["Makefile"] :line-comment "#"})

(defn- association [pattern language-id]
  {:regex (:regex (ignore/compile-pattern pattern)) :language-id language-id})

(deftest languages-learned-from-the-editor
  (try
    (catalog/learn-editor-languages! [zig makefile] [(association "*.zon" :zig) (association "*.inc" :php)])
    (testing "a learned language reads by extension and by file name, as a language without an adapter"
      (is (= :zig (:id (catalog/language-by-name "src/main.zig"))))
      (is (= :makefile (:id (catalog/language-by-name "Makefile"))))
      (is (= "Zig" (:label (catalog/language :zig))))
      (is (:editor? (catalog/language :zig)))
      (is (not (catalog/analyzed? :zig)))
      (is (not (catalog/file-type? :zig)))
      (is (= "//" (:line-comment (catalog/language :zig)))))
    (testing "associations claim the files the catalog leaves, for learned and catalog languages alike"
      (is (= :zig (:id (catalog/language-by-name "build.zon"))))
      (is (= :php (:id (catalog/language-by-name "lib/header.inc")))))
    (testing "the catalog keeps what it claims"
      (is (= :c (:id (catalog/language-by-name "include/main.h")))))
    (testing "the learned languages count among the known kinds"
      (is (some #(= :zig (:id %)) (catalog/known-kinds))))
    (testing "an id neither knows is still plain text"
      (is (= :plain (:id (catalog/language :cobol)))))
    (finally
      (catalog/learn-editor-languages! []))))

(deftest a-file-association-decides-before-the-catalog
  (try
    (catalog/learn-editor-languages! [] [(association "*.h" :cpp)])
    (is (= :cpp (:id (catalog/language-by-name "include/maze.h"))))
    (is (= :c (:id (catalog/language-by-name "src/maze.c"))))
    (finally
      (catalog/learn-editor-languages! []))))

(deftest what-only-some-languages-do-is-a-field-of-their-entries
  (is (:qualified-names? (catalog/language :clojure)))
  (is (:lisp? (catalog/language :clojure)))
  (is (not-any? #(:qualified-names? (catalog/language %)) [:python :javascript :edn]))
  (testing "colors and module loading are told apart"
    (is (= :javascript (catalog/language-family :typescript) (catalog/loading :typescript)))
    (is (= :c (catalog/language-family :cpp) (catalog/loading :cpp)))
    (is (= :python (catalog/loading :python)))))

(deftest nothing-learned-leaves-the-catalog-as-it-is
  (catalog/learn-editor-languages! [])
  (is (nil? (catalog/language-by-name "src/main.zig")))
  (is (= catalog/kinds (catalog/known-kinds))))
