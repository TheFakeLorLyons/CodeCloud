(ns codecloud.vscode.language-declarations-test
  (:require ["path" :as path]
            [cljs.test :refer [deftest is testing]]
            [codecloud.vscode.language-declarations :as declarations]))

(def ^:private zig-extension (path/resolve "extensions" "zig"))
(def ^:private more-extension (path/resolve "extensions" "more"))

(def ^:private contributions
  [{:extension-path zig-extension
    :declared-languages [{"id" "zig" "aliases" ["Zig" "zig"] "extensions" [".zig" ".ZON" ".d.zig"]
                 "configuration" "./language-configuration.json"}
                {"id" "plaintext" "extensions" [".txt"]}
                {"id" "codecloud" "extensions" [".cld"]}
                {"id" "shellscript" "extensions" [".sh"]}]
    :declared-grammars [{"language" "zig" "scopeName" "source.zig" "path" "./syntaxes/zig.tmLanguage.json"}
               {"scopeName" "zig.injection" "path" "./syntaxes/injection.json" "injectTo" ["source.zig"]}]}
   {:extension-path more-extension
    :declared-languages [{"id" "zig" "aliases" ["Ziggy"] "filenames" ["build.zig.zon"]}
                {"id" "makefile" "filenames" ["Makefile"]}]
    :declared-grammars []}])

(deftest declared-languages-beyond-the-catalog
  (let [by-id (into {} (map (juxt :id identity)) (declarations/languages contributions))]
    (testing "declarations of one language merge across extensions, the first label and configuration standing"
      (is (= {:id "zig" :label "Zig" :extensions #{"zig" "zon"} :file-names #{"build.zig.zon"}
              :configuration (path/join zig-extension "language-configuration.json")}
             (get by-id "zig"))))
    (testing "a language without aliases goes by its id"
      (is (= {:id "makefile" :label nil :extensions #{} :file-names #{"Makefile"} :configuration nil}
             (get by-id "makefile"))))
    (testing "plain text, cloud files, and the catalog's languages stay out"
      (is (= #{"zig" "makefile"} (set (keys by-id)))))))

(deftest grammars-by-scope
  (let [table (declarations/grammars contributions)]
    (is (= (path/join zig-extension "syntaxes" "zig.tmLanguage.json") (get-in table ["source.zig" :path])))
    (is (= "source.zig" (declarations/scope-of table "zig")))
    (is (= ["zig.injection"] (declarations/injections table "source.zig")))
    (is (nil? (declarations/scope-of table "makefile")))))

(deftest configurations-and-associations
  (testing "a configuration names its line comment as text or as an object"
    (is (= "//" (declarations/line-comment {"comments" {"lineComment" "//"}})))
    (is (= "#" (declarations/line-comment {"comments" {"lineComment" {"comment" "#" "noIndent" true}}})))
    (is (nil? (declarations/line-comment {"comments" {"blockComment" ["/*" "*/"]}}))))
  (testing "associations keep the languages the catalog or the declarations hold"
    (is (= [{:pattern "*.inc" :language-id :php}
            {:pattern "*.zon" :language-id :zig}]
           (declarations/associations {"*.zon" "zig" "*.inc" "php" "*.log" "log" "*.x" "unknown"}
                                      [{:id "zig"}])))))
