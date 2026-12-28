(ns codecloud.languages.c-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.languages.c.read :as c]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.scanner :as scanner]
            [codecloud.model.facts :as facts]
            [codecloud.model.snapshot :as snapshot]
            [codecloud.model.source :as source]))

(defn- tokens-of [language-id lines]
  (scanner/significant (scanner/token-stream language-id lines)))

(deftest finds-includes
  (is (= [["Board.hpp" false 1] ["vector" true 2] ["eeg/next.h" true 3]]
         (mapv (juxt :specifier :system? :line)
               (c/includes (tokens-of :cpp ["#include \"Board.hpp\""
                                                   "#include <vector>"
                                                   "#  include_next <eeg/next.h>"
                                                   "#include CONFIG_HEADER"
                                                   "// #include \"commented.h\""
                                                   "const char *text = \"#include <fake.h>\";"]))))))

(deftest code-a-constant-condition-leaves-out-is-not-read
  (let [parsed (atom nil)
        read-lines (fn [& lines]
                     (let [found (languages/analyze-file "a.c" (string/join "\n" lines)
                                                         {:parse-tree (fn [_grammar text _query] (reset! parsed (source/split-lines text)) [])})]
                       [@parsed (mapv :specifier (:imports found))]))]
    (is (= [["#if 0" "" "" "" "" "#else" "int live;" "#endif" "int after;"] []]
           (read-lines "#if 0" "#include \"old.h\"" "#ifdef X" "int dead;" "#endif" "#else" "int live;" "#endif" "int after;")))
    (is (= [["#if 1 // on" "#include \"new.h\"" "#elif X" "" "#else" "" "#endif"] ["new.h"]]
           (read-lines "#if 1 // on" "#include \"new.h\"" "#elif X" "int dead;" "#else" "int dead;" "#endif")))
    (is (= [["#if 0 && X" "int kept;" "#endif" "/*" "#if 0" "*/" "int live;"] []]
           (read-lines "#if 0 && X" "int kept;" "#endif" "/*" "#if 0" "*/" "int live;"))
        "only a lone 0 or 1, and none in a comment")))

(deftest reads-a-header-as-c-or-c++-by-its-code
  (is (= :c (c/file-language :c "include/filter.h" ["#ifdef __cplusplus" "extern \"C\" {" "#endif"
                                                           "double filter_sample(double sample);"
                                                           "#ifdef __cplusplus" "}" "#endif"])))
  (is (= :cpp (c/file-language :c "include/ring.h" ["namespace eeg {" "}"])))
  (is (= :cpp (c/file-language :c "include/board.h" ["class Board {" " public:" "  int read();" "};"])))
  (is (= :cpp (c/file-language :c "include/twice.h" ["inline int twice(int x) { return std::abs(x) * 2; }"])))
  (is (= :c (c/file-language :c "src/odd.c" ["namespace x {}"])) "a .c file stays C")
  (is (= :cpp (c/file-language :cpp "src/main.cpp" ["int main() {}"]))))

(defn- sample-facts []
  (let [path "test-resources/c-family/sample.cpp"]
    (languages/analyze-file path (fixtures/read-text path) {:parse-tree (fixtures/recorded-parse-tree path)})))

(deftest names-c++-definitions-as-written
  (let [file-facts (sample-facts)]
    (is (empty? (facts/problems file-facts)))
    (is (= :cpp (:language file-facts)))
    (is (= [[3 "SQUARE" :macro] [4 "LIMIT" :value] [7 "Ring" :type] [10 "Ring::Ring" :function]
            [12 "Ring::operator[]" :function] [13 "Ring::operator bool" :function]
            [14 "Ring::operator()" :function] [15 "Ring::Node" :type] [15 "Ring::Node::value" :function]
            [20 "Ring::front" :function] [23 "get_handler" :function] [24 "name_of" :function]
            [25 "cache" :function] [26 "Point" :type] [27 "Color" :type] [28 "Samples" :type]
            [29 "kRate" :value] [30 "helper" :function] [32 "hidden" :function] [35 "c_api" :function]
            [38 "debug_dump" :function] [40 "debug_dump" :function] [42 "TEST(RingTest, Grows)" :test]]
           (mapv (juxt :line :name :kind) (:definitions file-facts))))
    (testing "static functions and those in an unnamed namespace are private"
      (is (= #{"helper" "hidden"} (set (map :name (filter :private? (:definitions file-facts)))))))
    (testing "without a syntax tree a file still has its includes"
      (let [plain-facts (languages/analyze-file "test-resources/c-family/sample.cpp"
                                                (fixtures/read-text "test-resources/c-family/sample.cpp") {})]
        (is (empty? (:definitions plain-facts)))
        (is (= ["vector" "eeg/filter.hpp"] (mapv :specifier (:imports plain-facts))))))))

(defn- companions-of
  "{path companion}."
  [paths]
  (into {}
        (keep (fn [{:keys [path companion]}] (when companion [path companion])))
        (languages/linked (map (fn [path] {:path path :language :cpp}) paths) [])))

(deftest pairs-headers-with-their-sources
  (testing "in the same folder"
    (is (= {"eeg/Board.hpp" "eeg/Board.cpp"} (companions-of ["eeg/Board.hpp" "eeg/Board.cpp"]))))
  (testing "across folders, when one source and one header are left with the stem"
    (is (= {"include/filter.h" "src/filter.c"} (companions-of ["include/filter.h" "src/filter.c"]))))
  (testing "across folders, within the project both are in, when another has files of the same name"
    (is (= {"c/include/maze/level.h" "c/src/level.c", "cpp/include/maze/level.hpp" "cpp/src/level.cpp"}
           (companions-of ["c/include/maze/level.h" "c/src/level.c" "cpp/include/maze/level.hpp" "cpp/src/level.cpp"]))))
  (testing "across folders that run in parallel"
    (is (= {"include/net/core.h" "src/net/core.c", "include/disk/core.h" "src/disk/core.c"}
           (companions-of ["include/net/core.h" "include/disk/core.h" "src/net/core.c" "src/disk/core.c"]))))
  (testing "never when two sources could own the header"
    (is (= {} (companions-of ["include/util.h" "a/util.c" "b/util.c"])))
    (is (= {} (companions-of ["include/util.h" "src/posix/util.c" "src/windows/util.c" "tests/util.h"]))))
  (testing "never with a source of another module, though it is the nearest left"
    (is (= {} (companions-of ["modules/window/src/registry.hpp" "modules/network/src/registry.cpp" "tools/registry.hpp"]))))
  (testing "never with a source that is nearer another header"
    (is (= {"a/include/util.h" "a/src/util.c"} (companions-of ["a/include/util.h" "a/src/util.c" "b/util.h"]))))
  (testing "a header paired beside its source leaves a lone header elsewhere alone"
    (is (= {"src/a.h" "src/a.c"} (companions-of ["src/a.c" "src/a.h" "include/a.h"]))))
  (testing "an inline file follows the header beside it"
    (is (= "lib/ring.hpp" (get (companions-of ["lib/ring.hpp" "lib/ring.tpp"]) "lib/ring.tpp")))
    (is (= "src/x.cpp" (get (companions-of ["include/x.h" "include/x.inl" "src/x.cpp"]) "include/x.inl")))))

(def ^:private interface-text
  (str "module;\n#include <cmath>\nexport module geometry.shapes;\n"
       "export import :circles;\nimport <vector>;\nimport \"legacy.h\";\nimport std;\n"
       "export double area(double r) { return 3.14 * r * r; }\n"))

(defn- text-for-grammar [path text]
  (let [text-parsed (atom nil)]
    (languages/analyze-file path text {:parse-tree (fn [_language parsed-text _query]
                                                     (reset! text-parsed parsed-text)
                                                     [])})
    @text-parsed))

(deftest reads-cpp-modules
  (let [interface (languages/analyze-file "src/shapes.cppm" interface-text {})
        implementation (languages/analyze-file "src/shapes.cpp" "module geometry.shapes;\nimport :circles;\n" {})]
    (testing "a module unit names its module, its partition, and whether it exports them"
      (is (= {:name "geometry.shapes" :partition nil :export? true} (:module interface)))
      (is (= {:name "geometry.shapes" :partition nil :export? false} (:module implementation)))
      (is (= {:name "geometry.shapes" :partition "circles" :export? true}
             (:module (languages/analyze-file "src/circles.cppm" "export module geometry.shapes:circles;\n" {}))))
      (is (nil? (:module (languages/analyze-file "src/plain.cpp" "int module = 1;\n" {})))))
    (testing "imports name modules, partitions of the file's own module, and header units"
      (is (= [["cmath" :c-include] ["geometry.shapes:circles" :cpp-module] ["vector" :c-include]
              ["legacy.h" :c-include] ["std" :cpp-module]]
             (mapv (juxt :specifier :resolver) (:imports interface))))
      (is (= [["geometry.shapes" :cpp-module] ["geometry.shapes:circles" :cpp-module]]
             (mapv (juxt :specifier :resolver) (:imports implementation)))
          "an implementation unit imports its module's interface"))
    (testing "the grammar reads the code around module statements and export keywords in place"
      (let [interface-for-grammar (text-for-grammar "src/shapes.cppm" interface-text)]
        (is (= (count interface-text) (count interface-for-grammar)))
        (is (= ["" "#include <cmath>" "" "" "" "" "" "       double area(double r) { return 3.14 * r * r; }"]
               (mapv string/trimr (string/split-lines interface-for-grammar)))))
      (is (= ["" "" "  int f();" ""]
             (mapv string/trimr (string/split-lines (text-for-grammar "src/m.cppm" "export module m;\nexport {\n  int f();\n}\n"))))
          "an export block loses its braces")
      (is (= "export int f();\n" (text-for-grammar "src/plain.cpp" "export int f();\n"))
          "a file without module statements reads as it is"))))

(deftest pairs-module-interfaces-with-implementations
  (let [unit (fn [path module-name export? module-partition]
               {:path path :language :cpp :module {:name module-name :partition module-partition :export? export?}})
        paired (fn [file-facts]
                 (into {}
                       (keep (fn [{:keys [path companion]}] (when companion [path companion])))
                       (languages/linked file-facts [])))]
    (testing "an interface sits beside its only implementation"
      (is (= {"m/shapes.cppm" "m/shapes_impl.cpp"}
             (paired [(unit "m/shapes.cppm" "shapes" true nil) (unit "m/shapes_impl.cpp" "shapes" false nil)]))))
    (testing "among several implementations, beside the one sharing its stem"
      (is (= {"m/shapes.ixx" "m/shapes.cpp"}
             (paired [(unit "m/shapes.ixx" "shapes" true nil) (unit "m/shapes.cpp" "shapes" false nil)
                      (unit "m/draw.cpp" "shapes" false nil)]))))
    (testing "partitions, and interfaces whose implementations share no stem, stand alone"
      (is (= {} (paired [(unit "m/shapes.cppm" "shapes" true nil) (unit "m/a.cpp" "shapes" false nil)
                         (unit "m/b.cpp" "shapes" false nil) (unit "m/circles.cppm" "shapes" true "circles")]))))
    (testing "roles follow the module declaration"
      (is (= [:interface :implementation :interface :header]
             (mapv :file-role (languages/linked [(unit "m/shapes.cppm" "shapes" true nil)
                                                 (unit "m/shapes.cpp" "shapes" false nil)
                                                 (unit "m/circles.cppm" "shapes" true "circles")
                                                 {:path "m/shapes.hpp" :language :cpp}]
                                                [])))))))

(defn- built-snapshot
  "Of {path text}, build files included."
  [files include-paths]
  (snapshot/build-snapshot (for [[path text] files] (languages/analyze-file path text {}))
                           {:id :working-tree :label "Working tree" :time 0 :include-paths include-paths}))

(deftest resolves-includes
  (let [built (built-snapshot {"app/main.c" (str "#include \"util.h\"\n#include <config/limits.h>\n#include <stdio.h>\n"
                                                 "int main(void) { return twice(LIMIT); }\n")
                               "lib/include/util.h" "int twice(int x);\n"
                               "lib/util.c" "#include \"util.h\"\nint twice(int x) { return 2 * x; }\n"
                               "third/config/limits.h" "#define LIMIT 4\n"
                               "lib/CMakeLists.txt" "include_directories(include)\n"}
                              ["third"])]
    (is (= #{["app/main.c" "lib/include/util.h" :include] ["app/main.c" "third/config/limits.h" :include]
             ["lib/util.c" "lib/include/util.h" :include]}
           (set (map (juxt :from :to :kind) (:edges built)))))
    (is (= ["stdio.h"] (get-in built [:namespaces "app/main.c" :external-requires])))
    (testing "a header is a page of its own, naming the source beside it"
      (is (= ["lib/util.c"] (mapv :path (get-in built [:namespaces "lib/util.c" :files]))))
      (is (= {:file-role :header :companion "lib/util.c"}
             (select-keys (get-in built [:namespaces "lib/include/util.h" :files 0]) [:file-role :companion])))))
  (testing "a header found only by its ending goes to the nearest one, or to none on a tie"
    (let [files {"a/x/common.h" "" "b/x/common.h" ""}
          from-a (built-snapshot (assoc files "a/src/main.c" "#include \"x/common.h\"\n") [])
          from-c (built-snapshot (assoc files "c/main.c" "#include \"x/common.h\"\n") [])]
      (is (= [["a/src/main.c" "a/x/common.h"]] (mapv (juxt :from :to) (:edges from-a))))
      (is (empty? (:edges from-c)))
      (is (= ["x/common.h"] (get-in from-c [:namespaces "c/main.c" :external-requires]))))))

(deftest reads-include-folders-from-build-files
  (let [folders (fn [file-name text] (get-in (languages/analyze-file (str "native/" file-name) text {})
                                             [:manifest :include-folders]))]
    (is (= [{:folder "include" :base :manifest}
            {:folder "third_party/json/single_include" :base :root}
            {:folder "/opt/sdk/include" :base :absolute}]
           (folders "CMakeLists.txt"
                    (str "include_directories(include)\n"
                         "target_include_directories(app PUBLIC"
                         " $<BUILD_INTERFACE:${PROJECT_SOURCE_DIR}/third_party/json/single_include>"
                         " $<INSTALL_INTERFACE:include> ${OTHER}/x)\n"
                         "include_directories(SYSTEM /opt/sdk/include) # a comment (with parentheses)\n"))))
    (is (= ["/home/l/proj/native/include" "/home/l/proj/third" "/usr/include" "/home/l/proj/lib" "/home/l/proj/quoted"]
           (mapv :folder (folders "compile_commands.json"
                                  (str "[{\"directory\": \"/home/l/proj/build\","
                                       " \"command\": \"/usr/bin/c++ -I/home/l/proj/native/include -I ../third"
                                       " -isystem /usr/include -o x.o -c ../native/src/filter.c\","
                                       " \"file\": \"../native/src/filter.c\"},\n"
                                       " {\"directory\": \"/home/l/proj/build\","
                                       " \"arguments\": [\"c++\", \"-I\", \"/home/l/proj/lib\", \"-iquote../quoted\", \"-c\", \"x.cpp\"],"
                                       " \"file\": \"x.cpp\"}]")))))
    (is (= ["include" "third"] (mapv :folder (folders "compile_flags.txt" "-Iinclude\n-I\nthird\n-DDEBUG\n"))))
    (is (= ["include" "../shared"]
           (mapv :folder (folders "Makefile" "CFLAGS += -Iinclude -I$(SDK)/include\nall:\n\tcc -I ../shared -o app main.c\n"))))
    (is (= ["include" "gen"] (mapv :folder (folders "meson.build" "inc = include_directories('include', \"gen\")\n"))))))

(deftest lexes-raw-strings-and-digit-separators
  (let [lines ["auto json = R\"json({\"id\": \"}\"})json\";"
               "auto query = R\"(select *"
               "from t where x = ')')\";"
               "long big = 1'000'000; char brace = '{';"]
        tokenized (lexer/tokenize-lines (catalog/lexicon-for :cpp) lines)]
    (is (= lines (mapv #(apply str (map second %)) tokenized)))
    (testing "a raw string's braces and quotes stay inside it, across lines too"
      (is (not-any? #(= :bracket (first %)) (nth tokenized 0)))
      (is (= [:string "R\"(" ] (last (butlast (remove #(= :space (first %)) (nth tokenized 1)))))
          "the opening keeps its parenthesis")
      (is (not-any? #(= :bracket (first %)) (nth tokenized 2)))
      (is (= [:text ";"] (last (nth tokenized 2)))))
    (testing "apostrophes group digits"
      (is (some #{[:number "1'000'000"]} (nth tokenized 3)))
      (is (some #{[:string "'{'"]} (nth tokenized 3)))))
  (testing "the sample reads whole"
    (let [lines (source/split-lines (source/normalize-text (fixtures/read-text "test-resources/c-family/sample.cpp")))]
      (is (= lines (mapv #(apply str (map second %)) (lexer/tokenize-lines (catalog/lexicon-for :cpp) lines)))))))
