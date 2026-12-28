(ns codecloud.io.tree-sitter-test
  "The recorded tree-sitter matches are the grammars' own. CODECLOUD_RECORD
  records them again."
  (:require ["fs" :as fs]
            ["path" :as path]
            [cljs.test :refer [async deftest is]]
            [clojure.string :as string]
            [codecloud.fixtures :as fixtures]
            [codecloud.io.tree-sitter :as tree-sitter]
            [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]))

(defn- recorded-paths []
  (conj (vec (for [[path text] (fixtures/file-texts fixtures/polyglot-root)
                   :when (:grammar (catalog/language-for path (first (string/split-lines text))))]
               (str fixtures/polyglot-root "/" path)))
        "test-resources/c-family/sample.cpp"))

(defn- live-matches
  "{path {grammar matches}}."
  [parse]
  (into (sorted-map)
        (for [file-path (recorded-paths)
              :let [matches-by-grammar (atom {})
                    parse-and-keep (fn [language parsed-text query]
                                     (let [matches (parse language parsed-text query)]
                                       (swap! matches-by-grammar assoc language matches)
                                       matches))]]
          (do (languages/analyze-file file-path (fixtures/read-text file-path) {:parse-tree parse-and-keep})
              [file-path @matches-by-grammar]))))

(defn- recording-text
  "One match to a line, so changes read as diffs."
  [recorded]
  (str ";; What tree-sitter's grammars answer to the C family adapter's queries"
       " for the C and C++ test files.\n"
       ";; Recorded by running the tests with CODECLOUD_RECORD set.\n"
       "{"
       (string/join "\n "
                    (for [[file-path by-grammar] recorded
                          [grammar matches] by-grammar]
                      (str (pr-str file-path) "\n {" (pr-str grammar) "\n  ["
                           (string/join "\n   " (map pr-str matches))
                           "]}")))
       "}\n"))

(deftest recorded-matches-are-the-grammars'-own
  (async done
    (-> (tree-sitter/load-parser (path/resolve "dist"))
        (.then (fn [{:keys [parse error]}]
                 (is (nil? error))
                 (when parse
                   (let [live (live-matches parse)]
                     (if (.. js/process -env -CODECLOUD_RECORD)
                       (.writeFileSync fs (str "test-resources/" fixtures/tree-sitter-recording) (recording-text live))
                       (is (= (fixtures/expected fixtures/tree-sitter-recording) live)
                           "The grammars or queries changed: run the tests with CODECLOUD_RECORD=1 to record them again."))))
                 (done))))))
