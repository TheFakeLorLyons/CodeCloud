(ns codecloud.languages-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.structure :as structure]
            [codecloud.model.config :as config]
            [codecloud.model.facts :as facts]
            [codecloud.model.graph-test :as graph-test]
            [codecloud.model.source :as source]
            [codecloud.presentation.layers :as layers]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.wording :as wording]))

(deftest a-language's-parts-agree
  (testing "no two languages bring the same resolver or read the same project file"
    (doseq [part [:resolvers :manifests]
            :let [brought (mapcat (comp keys part) (vals languages/adapters))]]
      (is (seq brought))
      (is (= (count (set brought)) (count brought)) (str part " " (pr-str (sort-by str brought))))))
  (testing "every language has a lexicon, and names only languages there are"
    (doseq [{:keys [id lexicon family loading]} catalog/languages]
      (is (:patterns lexicon) (str id " has a lexicon"))
      (is (every? catalog/by-id (remove nil? [family loading])) (str id " names known languages")))))

(deftest a-look-keeps-the-readers-out-of-the-view
  (let [texts (fixtures/file-texts "src/codecloud/languages")]
    (doseq [{:keys [id]} catalog/languages]
      (is (contains? texts (str (name id) "/look.cljc")) (str id " has a folder of its own")))
    (doseq [[path text] texts
            :when (re-find #"/(?:look|names)\.cljc$" path)]
      (is (not (re-find #"\[codecloud\.languages\.[a-z]+\.(?:read|resolve|link)[ \]]" text))
          (str path " loads no reader")))))

(deftest languages-link-their-own-files
  (let [facts-of (fn [path & lines] (languages/analyze-file path (string/join "\n" lines) {}))
        files [(facts-of "b/board.hpp" "class Board {};") (facts-of "R/draw.R" "draw <- function() 1") (facts-of "a.py" "import os")
               (facts-of "b/board.cpp" "#include \"board.hpp\"") (facts-of "src/lib.rs" "mod maze;") (facts-of "src/maze.rs" "")]
        linked (languages/linked files [(languages/analyze-file "DESCRIPTION" "Package: maze\n" {})] {})]
    (is (= (map :path files) (map :path linked)) "in the order given")
    (is (= [:header nil nil :source nil nil] (map :file-role linked)))
    (is (= ["b/board.cpp" nil nil nil nil nil] (map :companion linked)))
    (is (= [nil [[:package ""]] nil nil nil nil] (map :shares-in linked)))
    (is (= [["src/maze.rs"] []] (map #(mapv :file (:imports %)) (take-last 2 linked))))
    (is (identical? (nth files 2) (nth linked 2)) "and a language without a :link stays as it was read")))

(deftest a-huge-or-minified-manifest-is-left-out
  (let [long-name (apply str (repeat 3000 "a"))]
    (is (nil? (languages/analyze-file "package.json" (str "{\"name\": \"" long-name "\"}") {})))
    (is (= :package (get-in (languages/analyze-file "package.json" "{\"name\": \"maze\"}\n" {}) [:manifest :kind])))))

(deftest analyzed-languages-are-those-with-adapters
  (is (= (set (keys languages/adapters))
         (set (map :id (filter :analyzed? catalog/languages)))))
  (is (catalog/analyzed? :typescript))
  (is (catalog/analyzed? :cpp))
  (is (not (catalog/analyzed? :kotlin)))
  (is (not (catalog/analyzed? :plain)))
  (is (= :javascript (catalog/language-family :typescript))))

(deftest finds-a-file's-language
  (testing "by extension, in any letter case"
    (is (= :clojure (:id (catalog/language-for "src/app/core.clj" nil))))
    (is (= :clojure (:id (catalog/language-for "tasks/release.BB" nil))))
    (is (= :cpp (:id (catalog/language-for "native/Board.hpp" nil))))
    (is (= :typescript (:id (catalog/language-for "web/util.tsx" nil)))))
  (testing "by file name"
    (is (= :ruby (:id (catalog/language-for "Rakefile" nil))))
    (is (= :shell (:id (catalog/language-for "home/.bashrc" nil)))))
  (testing "by the program a shebang names, without version digits"
    (is (= "bb" (catalog/interpreter-of "#!/usr/bin/env bb")))
    (is (= "python" (catalog/interpreter-of "#!/usr/bin/python3")))
    (is (= "bash" (catalog/interpreter-of "#!/bin/bash -e")))
    (is (= "node" (catalog/interpreter-of "#!/usr/bin/env -S node --no-warnings")))
    (is (nil? (catalog/interpreter-of "(ns not.a.shebang)")))
    (is (= :clojure (:id (catalog/language-for "scripts/deploy" "#!/usr/bin/env bb"))))
    (is (= :python (:id (catalog/language-for "bin/train" "#!/usr/bin/env python3")))))
  (is (= :plain (:id (catalog/language-for "notes/todo.txt" "remember the milk"))))
  (is (= :markdown (:id (catalog/language-for "README.md" "# Orchard"))))
  (is (nil? (catalog/language-for "notes/todo.adoc" "remember the milk")))
  (testing "a file without an extension stays a candidate until its first line is read"
    (is (catalog/extensionless? "bin/deploy"))
    (is (not (catalog/extensionless? "Rakefile")))
    (is (not (catalog/extensionless? ".gitignore")))))

(deftest adapters-keep-the-facts-contract
  (doseq [[path text] graph-test/sources]
    (let [file-facts (languages/analyze-file path text {})]
      (is (empty? (facts/problems file-facts)) path)
      (is (= :clojure (:language file-facts)) path)))
  (testing "a file's unit is its namespace, or its own path when it declares none"
    (is (= "shop.db" (:unit-id (languages/analyze-file "src/shop/db.cljs" "(ns shop.db)" {}))))
    (is (= "build.clj" (:unit-id (languages/analyze-file "build.clj" "(println 1)" {})))))
  (testing "a file of a language without an adapter reads as plain text"
    (let [file-facts (languages/analyze-file "native/filter.go" "func main() {\n  run() // TODO\n}\n"
                                             {:flags {"todo" {:text ["TODO"] :symbols []}}})]
      (is (empty? (facts/problems file-facts)))
      (is (= :go (:language file-facts)))
      (is (= "native/filter.go" (:unit-id file-facts)))
      (is (= 3 (:line-count file-facts)))
      (is (= {"todo" 1} (:flag-counts file-facts)))))
  (testing "the checker names what breaks the contract"
    (is (= [":path must be a string." ":line-count must be a count."]
           (facts/problems {:language :clojure :unit-id "x" :line-count -1 :longest-line 0}))))
  (testing "a fact an adapter may leave out is checked only when present"
    (let [required-facts {:path "a.py" :language :python :unit-id "a.py" :line-count 1 :longest-line 1}]
      (is (empty? (facts/problems required-facts)))
      (is (= [":flag-counts must be a map."] (facts/problems (assoc required-facts :flag-counts nil)))))))

(deftest leaves-out-files-that-are-not-source
  (is (= :binary (languages/skip-reason "bin/tool" (str "\u007fELF" "\u0000\u0000"))))
  (is (= :minified (languages/skip-reason "web/vendor.min.js" "var a=1;")))
  (is (= :minified (languages/skip-reason "web/bundle.js" (apply str (repeat 3000 "x")))))
  (is (= :too-large (languages/skip-reason "data/huge.py" (apply str (repeat 1000001 "\n")))))
  (is (nil? (languages/skip-reason "src/ok.py" "import os\n")))
  (testing "an extensionless file reads only when its shebang names a known program"
    (is (nil? (languages/analyze-file "LICENSE" "MIT License\n" {})))
    (is (= :shell (:language (languages/analyze-file "bin/deploy" "#!/usr/bin/env bash\nrsync -a web/ server:\n" {}))))))

(defn- polyglot-facts
  "By path, manifests included."
  []
  (into (sorted-map)
        (keep (fn [[path text]]
                (when (fixtures/source-path? config/default-config path)
                  (when-let [file-facts (languages/analyze-file
                                         path text
                                         {:parse-tree (fixtures/recorded-parse-tree (str fixtures/polyglot-root "/" path))})]
                    [path file-facts]))))
        (fixtures/file-texts fixtures/polyglot-root)))

(defn- polyglot-snapshot []
  (fixtures/build-snapshot (vals (polyglot-facts)) {:id :working-tree :label "Working tree" :time 0}))

(deftest file-types-stand-apart-from-languages
  (is (catalog/file-type? :markdown))
  (is (not (catalog/file-type? :clojure)))
  (is (catalog/editable? :edn) "a file type's text needs no adapter")
  (is (not (catalog/editable? :kotlin)) "a language without an adapter stays read-only")
  (is (= "Mermaid" (:label (catalog/language :mermaid)))))

(deftest reads-the-polyglot-fixture
  (let [{expected-languages :languages :keys [skipped unread manifests pairs]} (fixtures/expected "polyglot.edn")
        texts (fixtures/file-texts fixtures/polyglot-root)
        read-by-name (into {} (filter (fn [[path]] (fixtures/source-path? config/default-config path))) texts)
        all-facts (polyglot-facts)
        facts-by-path (into (sorted-map) (remove (comp :manifest val)) all-facts)]
    (is (= unread (set (remove (set (keys read-by-name)) (keys texts)))))
    (is (= skipped (set (remove (set (keys all-facts)) (keys read-by-name)))))
    (is (= manifests (set (keep (fn [[path file-facts]] (when (:manifest file-facts) path)) all-facts))))
    (is (= expected-languages (update-vals facts-by-path :language)))
    (doseq [[path file-facts] facts-by-path]
      (is (empty? (facts/problems file-facts)) path))
    (let [built (polyglot-snapshot)]
      (is (= pairs (into {}
                         (keep (fn [{:keys [path companion]}] (when companion [path companion])))
                         (languages/linked (vals facts-by-path) [] {}))))
      (is (= (frequencies (vals expected-languages)) (get-in built [:totals :languages])))
      (is (= (count facts-by-path) (get-in built [:totals :files])))
      (is (= :module (get-in built [:namespaces "web/index.html" :kind])))
      (is (= :namespace (get-in built [:namespaces "app.core" :kind])))
      (is (= :html (get-in built [:namespaces "web/index.html" :files 0 :language]))))))

(deftest resolves-the-polyglot-fixture's-imports
  (let [{:keys [edges cross-language loops external]} (fixtures/expected "polyglot.edn")
        built (polyglot-snapshot)]
    (is (= edges (set (map (juxt :from :to :kind) (:edges built)))))
    (is (= cross-language (set (keep (fn [{:keys [from to cross-language?]}] (when cross-language? [from to]))
                                     (:edges built)))))
    (testing "loops their languages allow are warnings, not cycles"
      (is (= loops (set (map (comp set :members) (:cycles built)))))
      (is (every? #(= :warning (:severity %)) (:cycles built)))
      (is (zero? (get-in built [:totals :cycles])))
      (is (= 2 (get-in built [:totals :cycle-warnings])))
      (is (every? :cycle-warning?
                  (filter (fn [{:keys [from to]}] (some #(and (contains? % from) (contains? % to)) loops))
                          (:edges built))))
      (is (= :warning (get-in built [:namespaces "src/eeg/board.py" :cycle-severity]))))
    (is (= external (into {}
                          (keep (fn [[id node]] (when (seq (:external-requires node)) [id (:external-requires node)])))
                          (:namespaces built))))))

(defn- tokens-of [path]
  (let [text (source/normalize-text (fixtures/read-text (str fixtures/polyglot-root "/" path)))
        lines (source/split-lines text)
        language (catalog/language-for path (first lines))]
    (lexer/tokenize-lines (catalog/lexicon-for (:id language)) lines)))

(defn- line-kinds
  "Without spaces."
  [tokenized line-number]
  (into [] (comp (remove #(= :space (first %))) (map first)) (nth tokenized (dec line-number))))

(defn- line-tokens [tokenized line-number]
  (into [] (remove #(= :space (first %))) (nth tokenized (dec line-number))))

(defn- line-starting
  "One-based."
  [tokenized prefix]
  (inc (first (keep-indexed (fn [index tokens]
                              (when (string/starts-with? (apply str (map second tokens)) prefix) index))
                            tokenized))))

(deftest every-lexicon-keeps-every-character
  (doseq [[path text] (fixtures/file-texts fixtures/polyglot-root)
          :let [language (catalog/language-for path (first (string/split-lines text)))]
          :when language
          :let [lines (source/split-lines (source/normalize-text text))]]
    (is (= lines (mapv #(apply str (map second %)) (lexer/tokenize-lines (catalog/lexicon-for (:id language)) lines)))
        path)))

(deftest lexes-the-polyglot-fixture
  (testing "comments and strings that cross lines stay whole"
    (let [html (tokens-of "web/index.html")]
      (is (= [:comment] (line-kinds html 13) (line-kinds html 14))))
    (let [colors (tokens-of "web/js/colors.js")]
      (is (= [:comment] (line-kinds colors 3) (line-kinds colors 4)))))
  (testing "HTML reads tags, attributes, and the script and style inside it"
    (let [html (tokens-of "web/index.html")]
      (is (= [[:bracket "<"] [:special "link"] [:keyword "rel"] [:text "="] [:string "\"stylesheet\""]
              [:keyword "href"] [:text "="] [:string "\"css/main.css\""] [:bracket ">"]]
             (line-tokens html 6)))
      (is (= [[:definition "body"] [:bracket "{"] [:keyword "margin"] [:text ":"] [:number "0"] [:text ";"] [:bracket "}"]]
             (line-tokens html 9)))
      (is (some #{[:string "\"ready </p>\""]} (line-tokens html 19)))
      (is (= [[:bracket "</"] [:special "script"] [:bracket ">"]] (line-tokens html 20)))))
  (testing "a heredoc reads as a string up to its delimiter"
    (let [shell (tokens-of "bin/run.sh")]
      (is (= [[:text "cat"] [:reader "<<EOF"]] (line-tokens shell 21)))
      (is (= [:string] (line-kinds shell 22)))
      (is (= [[:reader "EOF"]] (line-tokens shell 23)))
      (is (= [:keyword :string :reader :string] (line-kinds shell 24)))))
  (testing "a regular expression in JavaScript reads as one string"
    (is (some #{[:string "/\"(\\w+)\"/"]} (line-tokens (tokens-of "web/js/app.js") 6))))
  (testing "reserved words, definitions, and decorators in Python"
    (let [stream (tokens-of "src/eeg/stream.py")]
      (is (= [[:special "class"] [:definition "Stream"] [:text ":"]]
             (line-tokens stream (line-starting stream "class Stream"))))
      (is (= [:special :special :definition :bracket :text :bracket :text] (line-kinds stream 18))))))

(deftest words-between-jsx-tags-hide-no-definitions
  (doseq [[words item] {"two closing tags" "<li><b>{name}</b></li>"
                        "an apostrophe" "<li>Don't</li>"
                        "an apostrophe after an accent" "<li>café's</li>"
                        "a possessive" "<li>{name}'s page</li>"
                        "inches" "<li>5\" wide</li>"
                        "an address" "<li>see https://example.com</li>"
                        "a slash" "<li><b>1</b> / 2 </li>"
                        "a backtick" "<li>use ` here</li>"
                        "a backtick first" "<li>` is one</li>"}
          path ["web/menu.jsx" "web/menu.tsx"]]
    (let [text (str "function Menu({names}) {\n"
                    "  return <ul>{names.map(name => " item ")}</ul>;\n"
                    "}\n"
                    "function Below() {}\n")]
      (is (= ["Menu" "Below"] (map :name (:definitions (languages/analyze-file path text {}))))
          (str words " in " path)))))

(deftest code-between-jsx-tags-stays-code
  (let [tokens-in (fn [line] (first (lexer/tokenize-lines (catalog/lexicon-for :javascript) [line])))]
    (is (some #{[:text "ripe"]} (tokens-in "<li><b>{name}</b> / {ripe(tree)}</li>")) "after a slash between elements")
    (is (not-any? #(contains? #{:string :comment} (first %)) (tokens-in "<p>Don't see https://example.com/a or /b</p>")))))

(deftest code-keeps-its-strings-regexes-and-comments
  (doseq [[line kind token-text] [["return /[({]/.test(x)" :string "/[({]/"]
                                  ["const f = x => /a\\/b/g" :string "/a\\/b/"]
                                  ["path.split(/[/(]/)" :string "/[/(]/"]
                                  ["import a from\"./a\"" :string "\"./a\""]
                                  ["case'x': run()" :string "'x'"]
                                  ["run('x', \"y\")" :string "\"y\""]
                                  ["{a:// why" :comment "// why"]]]
    (is (some #{[kind token-text]} (first (lexer/tokenize-lines (catalog/lexicon-for :javascript) [line])))
        line)))

(deftest template-strings-hold-code
  (let [tokens-in (fn [& lines] (into [] cat (lexer/tokenize-lines (catalog/lexicon-for :javascript) (vec lines))))]
    (testing "what stands between ${ and } is code, with braces and templates of its own"
      (is (= [[:string "`"] [:string "a "] [:reader "${"] [:text "b"] [:bracket "}"] [:reader "}"] [:string "`"]]
             (remove (comp #{"c" ":" " " "1" "(" ")" "{"} second) (tokens-in "`a ${b({c: 1})}`"))))
      (is (= [[:text "+"] [:text "tail"]]
             (filterv (comp #{"+" "tail"} second) (tokens-in "`x ${a ? `({` : {b: \"}\"}.b} \\` $5` + tail")))))
    (testing "a template runs on over lines"
      (is (= [[:string "`"] [:string "one"] [:string "two "] [:reader "${"] [:text "three"] [:reader "}"] [:string "`"] [:text ";"]]
             (tokens-in "`one" "two ${three}`;"))))
    (testing "a name or a type's arguments may tag one"
      (is (= [:string "`"] (last (tokens-in "styled.div<Props>`"))))
      (is (= [:string "`"] (last (tokens-in "String.raw`"))))))
  (testing "a template holding another, or a stray bracket, hides no definitions"
    (is (= ["Menu" "Below"]
           (map :name (:definitions (languages/analyze-file "a.js" (str "function Menu(a) {\n  return `x ${a ? `({` : \"\"} y`;\n}\n"
                                                                        "function Below() {}\n")
                                                            {})))))))

(deftest nesting-depths-count-what-is-open
  (let [token (fn [kind text] {:kind kind :text text})]
    (testing "a closer stands at its opener's depth, and a stray closer at the top"
      (is (= [0 1 1 0 0 0] (structure/bracket-depths (mapv #(token :bracket %) ["(" "[" "]" ")" ")" "{"])))))
    (testing "any pair of predicates can name the openers and closers, as shell's words do"
      (is (= [0 0 1 1 1 1 0]
             (structure/nesting-depths (comp #{"do" "then"} :text) (comp #{"done" "fi"} :text)
                               (mapv #(token :special %) ["for" "do" "echo" "if" "then" "fi" "done"])))))))

(deftest finds-definitions-and-complection
  (let [{expected-definitions :definitions :keys [hotspots inbound forms]} (fixtures/expected "polyglot.edn")
        facts-by-path (polyglot-facts)
        built (polyglot-snapshot)]
    (doseq [[path definitions] expected-definitions]
      (is (= definitions (mapv (juxt :name :kind) (get-in facts-by-path [path :definitions]))) path))
    (testing "hotspots match hand counts"
      (is (= hotspots
             (into {}
                   (keep (fn [[path file-facts]]
                           (when (and (not= :clojure (:language file-facts)) (seq (:measured-forms file-facts)))
                             [path (mapv (juxt :name :score :excesses) (:measured-forms file-facts))])))
                   facts-by-path))))
    (testing "uses of imported names count toward the definitions they reach"
      (doseq [[path counts] inbound]
        (is (= counts (into {}
                            (keep (fn [{definition-name :name :keys [inbound-count]}]
                                    (when (pos? inbound-count) [definition-name inbound-count])))
                            (get-in built [:namespaces path :definitions])))
            path)))
    (testing "top-level forms span whole statements, blocks, and rules"
      (doseq [[path spans] forms]
        (is (= spans (mapv (juxt :line :end-line) (get-in facts-by-path [path :top-level-forms]))) path)))
    (testing "the cloud file's flags reach names written with dots"
      (let [flagged (languages/analyze-file "src/eeg/board.py" (get (fixtures/file-texts fixtures/polyglot-root) "src/eeg/board.py")
                                            {:flags {"sleeping" {:text [] :symbols ["time.sleep"]}}})]
        (is (= {"sleeping" 1} (:flag-counts flagged)))
        (is (= [["connect" 0.5 {:flags {"sleeping" 1}}]] (mapv (juxt :name :score :excesses) (:measured-forms flagged))))))))

(defn- definitions-in
  "[[name kind line end-line]]."
  [path & lines]
  (mapv (juxt :name :kind :line :end-line)
        (:definitions (languages/analyze-file path (string/join "\n" lines) {}))))

(deftest finds-what-a-script-exports-without-naming
  (testing "a default export is named default, or by its own name when it has one"
    (is (= [["default" :function 1 3]] (definitions-in "a.js" "export default function () {" "  return 1" "}")))
    (is (= [["default" :function 1 1]] (definitions-in "a.js" "export default async (a) => a;")))
    (is (= [["default" :value 1 3]] (definitions-in "a.js" "export default {" "  a: 1" "}")))
    (is (= [["default" :type 1 3] ["default.run" :function 2 2]]
           (definitions-in "a.js" "export default class extends Base {" "  run() {}" "}")))
    (is (= [["go" :function 1 1]] (definitions-in "a.js" "function go() {}" "export default go;"))))
  (testing "names given to exports are definitions, unless they only pass on another name"
    (is (= [["run" :function 1 3] ["WIDTH" :value 4 4] ["walk" :function 7 7]]
           (definitions-in "a.js" "exports.run = function (a) {" "  return a" "}" "exports.WIDTH = 3;" "exports.same = same;"
                           "exports.a = exports.b = void 0;" "module.exports.walk = x => x + 1;"))))
  (testing "so are the functions and values written out in module.exports"
    (is (= [["module.exports" :function 1 1]] (definitions-in "a.js" "module.exports = (a) => a;" "module.exports = load();")))
    (is (= [["draw" :function 3 3] ["dig" :function 4 4] ["fill" :function 5 5] ["SIZE" :value 7 7] ["floor" :function 8 8]]
           (definitions-in "a.js" "module.exports = {" "  carve," "  draw() { return {a: 1} }," "  dig: function (x) {},"
                           "  fill: async (x) => x," "  water: other," "  SIZE: 3," "  get floor() { return 1 }," "  ...rest" "};")))))

(deftest finds-every-name-a-declaration-binds
  (is (= [["a" :value 1 1] ["c" :value 1 1] ["d" :value 1 1] ["rest" :value 1 1]]
         (definitions-in "a.js" "const { a, b: { c }, d = {x: 1}, ...rest } = load();")))
  (is (= [["first" :value 1 1] ["second" :value 1 1]] (definitions-in "a.js" "const [first, , [second]] = many();")))
  (is (= [["one" :value 1 1] ["two" :function 1 1]] (definitions-in "a.js" "let one = 1, two = (a, b) => a;")))
  (testing "names taken from a module are imports"
    (is (= [] (definitions-in "a.js" "const { carve } = require(\"./x\");" "const { dig } = await import(\"./x\");"))))
  (testing "a type's commas start no name"
    (is (= [["m" :value 1 1] ["g" :function 2 2]]
           (definitions-in "a.ts" "const m: Map<string, number> = new Map();" "const g = <T,>(x: T): T => x;"))))
  (testing "nor does a type that ends its line hide the statement below"
    (is (= [["Theme" :type 1 3] ["size" :value 4 4] ["wide" :value 4 4] ["Both" :type 5 6] ["next" :value 7 7]]
           (definitions-in "a.ts" "type Theme = Pick<Level," "  string>" ">" "let size, wide" "type Both = Pick<Level, string> & {" "}"
                           "const next: Set<string> = 1"))))
  (testing "a brace, extends, or implements on a line of its own goes on with the line above"
    (is (= [["Level" :type 1 6] ["Level.draw" :function 5 6] ["dig" :function 7 9]]
           (definitions-in "a.ts" "class Level" "  extends Base<string>" "  implements Drawn" "{" "  draw()" "  { } }" "function dig()" "{" "}"))))
  (testing "an enum is a type, const or not"
    (is (= [["Side" :type 1 1] ["Way" :type 2 2]]
           (definitions-in "a.ts" "export const enum Side { Left }" "declare enum Way { Up }")))))

(deftest finds-every-method-of-a-class
  (is (= [["Level" :type 1 21] ["Level.handle" :function 4 6] ["Level.changed" :function 9 9] ["Level.#load" :function 10 10]
          ["Level.run" :function 11 13] ["Level.shape" :function 14 14] ["Level.reset" :function 15 15]
          ["Level.walk" :function 16 16] ["Level.get" :function 17 17] ["Level.delete" :function 19 19]
          ["Level.over" :function 20 20]]
         (definitions-in "a.ts" "export class Level<T> extends Base<T> {" "  static count = 0" "  #seed = 1;"
                         "  handle = (event: Event): void => {" "    go({a: 1})" "  }" "  plain: Map<string, number>"
                         "  @Output()" "  changed = function () {}" "  #load() {}"
                         "  private async run<K extends keyof T, V>(key: K): Promise<{ a: V }> {" "    return this.x" "  }"
                         "  shape(): { a: number } { return {a: 1} }" "  abstract reset(): void;" "  static async *walk() {}"
                         "  get() { return 2 }" "  static { init() }" "  delete(x) {}" "  over(a: string): void; over(a: any) {}" "}"))))

(deftest finds-every-name-a-python-file-assigns
  (testing "names assigned together, unpacked, or in turn"
    (is (= [["a" :value 1 1] ["b" :value 1 1] ["rest" :value 1 1] ["low" :value 2 2] ["high" :value 2 2]]
           (definitions-in "a.py" "a, (b, *rest) = load(x, y=1)" "low = high = 3" "self.x = 1" "found[at] = 2" "a += 1"
                           "print(a, sep=b)"))))
  (testing "not the parameters of a lambda"
    (is (= [["add" :value 1 1] ["sum" :value 1 1] ["tries" :value 2 2]]
           (definitions-in "a.py" "add = sum = lambda a, b=1, *c: a + b" "tries = 3"))))
  (testing "names an if or a try gives, each once"
    (is (= [["fast" :value 2 2] ["json" :value 8 8] ["slow" :value 9 10]]
           (definitions-in "a.py" "if FAST:" "    fast = 1" "else:" "    fast = 2" "try:" "    import json" "except: # none"
                           "    json = None" "    slow = (1," "      2)" "for at in rows:" "    last = at"))
        "but not what a loop leaves"))
  (testing "a class's own names, and not those of its methods"
    (is (= [["Level" :type 1 8] ["Level.Side" :type 4 5] ["Level.draw" :function 6 8] ["Level.width" :value 2 2]
            ["Level.floor" :value 3 3] ["Level.Side.NORTH" :value 5 5]]
           (definitions-in "a.py" "class Level:" "    width: int" "    floor = \".\"" "    class Side:" "        NORTH = 1"
                           "    def draw(self):" "        self.at = 1" "        row = 2"))))
  (testing "a closing bracket on a line of its own ends what it closes"
    (is (= [["Maze" :type 1 5] ["Maze.walk" :function 4 5] ["SIZES" :value 6 8]]
           (definitions-in "a.py" "class Maze(" "    Grid," "):" "    def walk(self):" "        pass" "SIZES = [" "    1," "]"))))
  (testing "a type alias is a type"
    (is (= [["Cell" :type 1 1] ["Pair" :type 2 2] ["type" :value 3 3]]
           (definitions-in "a.py" "type Cell = int" "type Pair[T] = tuple[T, T]" "type = 3")))))

(deftest finds-what-a-shell-script-defines
  (testing "functions in either form, in an if too, but not in another function"
    (is (= [["one" :function 1 3] ["two" :function 4 5] ["_three" :function 7 7] ["four" :function 9 9]]
           (definitions-in "a.sh" "one() {" "  inner() { :; }" "}" "function two" "{ :; }" "if [[ -n $x ]]; then"
                           "  _three () { echo a; }" "else" "  four() ( cd /; )" "fi"))))
  (testing "a case's patterns close nothing"
    (is (= [["play" :function 1 6] ["stop" :function 7 7]]
           (definitions-in "a.sh" "play() {" "  case $1 in" "    w) step=0 ;;" "    (d | e) step=1 ;;" "  esac" "}" "stop() { :; }"))))
  (testing "arithmetic, and a ${ } within another, end where they should"
    (is (= [["ask" :function 1 4] ["stop" :function 5 5]]
           (definitions-in "a.sh" "ask() {" "  (( 10#$1 >= $((2 + (3 * 4))) )) && return"
                           "  echo \"${1##\"${root}\"/}\"" "}" "stop() { :; }"))))
  (testing "a $'...' string goes on past \\'"
    (is (= [["ask" :function 1 1] ["stop" :function 2 2]]
           (definitions-in "a.sh" "ask() { echo $'it\\'s {'; }" "stop() { :; }"))))
  (testing "neither a here-string nor a shift opens a here document"
    (doseq [line ["  read -r word <<< \"$line\"" "  tr a b <<<word" "  (( mask = 1 << bits ))" "  mask=$(( 1 << bits ))"]]
      (is (= [["ask" :function 1 3] ["stop" :function 4 4]]
             (definitions-in "a.sh" "ask() {" line "}" "stop() { :; }"))
          line)))
  (testing "a word such as while among a command's arguments opens nothing"
    (is (= [["cleanup" :function 1 5] ["stop" :function 6 6]]
           (definitions-in "a.sh" "cleanup() {" "  end_all $1 while; for a in b; do :; \\" "  done" "  while true; do :; done; echo done" "}" "stop() { :; }"))))
  (testing "an empty list is a value"
    (is (= [["names" :value 1 1]] (definitions-in "a.sh" "names=()" "for name in a b; do names+=($name); done"))))
  (testing "a body without braces"
    (is (= [["named" :function 1 4] ["stop" :function 5 5]]
           (definitions-in "a.sh" "named()" "  case $1 in" "    0) echo none ;;" "  esac" "stop() { :; }"))))
  (testing "variables given values outside functions, each once"
    (is (= [["run" :function 5 5] ["A" :value 1 1] ["B" :value 1 1] ["MASK" :value 2 2] ["MAP" :value 3 3] ["LIST" :value 4 4]
            ["C" :value 6 6]]
           (definitions-in "a.sh" "A=1 B=\"$(date) x\"" "readonly MASK=0xFF" "declare -gA MAP" "export LIST=(1 2)"
                           "run() { D=1; }" "[[ $A ]] || C=2" "A=3" "IFS= read -r line" "A+=1" "export PATH" "declare -f run"))
        "not those set for one command")))

(deftest a-sourcing-script-uses-what-it-sources
  (let [read-as (fn [path & lines] (languages/analyze-file path (string/join "\n" lines) {}))
        built (fixtures/build-snapshot [(read-as "run.sh" "source lib/rng.sh" "bash lib/other.sh" "roll" "roll; echo \"${SEED}\"" "MASK=1")
                                        (read-as "lib/rng.sh" "SEED=1 MASK=2" "roll() { echo $((SEED & MASK)); }" "roll")
                                        (read-as "lib/other.sh" "SEED=3")]
                                       {})
        counts (fn [id] (into {} (map (juxt :name :inbound-count)) (get-in built [:namespaces id :definitions])))]
    (is (= {"roll" 2 "SEED" 1 "MASK" 0} (counts "lib/rng.sh")))
    (is (= {"SEED" 0} (counts "lib/other.sh")) "a script it only runs keeps its names to itself")))

(deftest a-script-runs-the-files-of-any-language-with-a-program
  (let [run-by (fn [line] (mapv (juxt :specifier :resolver) (:imports (languages/analyze-file "run.sh" line {}))))]
    (doseq [{:keys [id shebangs extensions]} catalog/languages
            program shebangs
            :let [path (str "tools/build." (first (sort extensions)))]]
      (is (= [[path :path]] (run-by (str program " " path))) (str program " runs a file of " (name id))))
    (testing "Python and Clojure also run a module by its name"
      (is (= [["tools.build" :python-module]] (run-by "python3 -m tools.build")))
      (is (= [["tools.build" :clojure-namespace]] (run-by "clojure -m tools.build"))))
    (testing "code in place of a file is no file"
      (doseq [line ["python3 -c 'print(1)'" "bash -lc 'make all'" "node -e 'draw()'" "node -p SIZE" "perl -lne 'print'"
                    "php -r 'draw();'"]]
        (is (= [] (run-by line)) line))
      (is (= [["build.sh" :path]] (run-by "bash -e build.sh")) "where -e is for errors")
      (is (= [["build.py" :path]] (run-by "python3 build.py -c 3")) "after a file, options are its own"))))

(deftest finds-what-a-style-sheet-defines
  (testing "rules, custom properties, and animations, each name where it is first styled"
    (is (= [["--ink" :value 1 1] ["#level" :selector 2 4] ["--gap" :value 3 3] [".cell" :selector 5 5] [".map" :selector 6 6]
            ["hum" :value 7 7] ["--dread" :value 8 8]]
           (definitions-in "a.css" ":root { --ink: #222; }" ".map > li:not(.wide), #level {" "  --gap: 1px;" "}"
                           ".map .cell[title=\".x\"]::before { content: \"}\"; }" ".map { margin: 0.5em; }"
                           "@media print { @keyframes hum { 50% { opacity: 0; } } }"
                           "@property --dread { syntax: \"<number>\"; }"))))
  (testing "a name nothing styles, where it is first written"
    (is (= [[".cell" :selector 1 1] ["#exits" :selector 1 1] [".wall" :selector 2 2]]
           (definitions-in "a.css" "#exits:hover ~ .cell { margin: 0; }" ".wall p { margin: 0; }"))))
  (testing "Sass variables, mixins, functions, and nested rules"
    (is (= [["$ink" :value 1 1] ["panel" :function 2 2] ["double" :function 3 3] ["%box" :selector 4 4] [".cell" :selector 5 8]
            [".cell--wall" :selector 6 6]]
           (definitions-in "a.scss" "$ink: #222;" "@mixin panel($gap: 1px) { margin: $gap; }"
                           "@function double($of) { @return $of * 2; }" "%box { margin: 0; }" ".cell {"
                           "  &--wall { @include panel; }" "  &:hover, .wide-#{$ink} { $local: 1; }" "}"))))
  (testing "the same without braces"
    (is (= [["$ink" :value 1 1] ["panel" :function 2 3] [".cell" :selector 4 8] [".cell--wall" :selector 5 6]]
           (definitions-in "a.sass" "$ink: #222" "=panel($gap)" "  margin: $gap" ".cell" "  &--wall" "    +panel(1px)"
                           "  color: $ink" "  margin: 0"))))
  (testing "Less variables and mixins"
    (is (= [["@ink" :value 1 1] [".panel" :function 2 2] [".cell" :selector 3 3]]
           (definitions-in "a.less" "@ink: #222;" ".panel(@gap; @wide: 1px) when (@gap > 0) { margin: @gap; }"
                           ".cell { .panel(1px; 2px); color: @ink; }")))))

(deftest finds-what-a-page-defines
  (is (= [["#map" :selector 2 2] ["#exits" :selector 9 9] ["--ink" :value 3 3] [".cell" :selector 4 4] ["start" :function 6 6]]
         (definitions-in "a.html" "<!doctype html>" "<main id=\"map\" class=\"wide\"><style>" ":root { --ink: #222; }"
                         ".cell { margin: 0; }" "</style><script type=\"module\">" "function start() { return 1; }" "</script>"
                         "<script type=\"application/json\">{\"id\": 1}</script>" "<p id='exits'>function not() {}</p>"))))

(deftest reads-attributes-that-have-no-value
  (let [read-page (fn [& lines] (languages/analyze-file "a.html" (string/join "\n" lines) {}))]
    (is (= [["maze.js" :script] ["map.html" :link]]
           (map (juxt :specifier :kind) (:imports (read-page "<script src=\"maze.js\" type></script>" "<a rel href=\"map.html\" as>map</a>" "<link rel href>")))))))

(deftest a-page-uses-what-its-sheets-and-scripts-define
  (let [read-as (fn [path & lines] (languages/analyze-file path (string/join "\n" lines) {}))
        built (fixtures/build-snapshot
               [(read-as "a.html" "<link rel=\"stylesheet\" href=\"a.css\">" "<script src=\"a.js\"></script>"
                         "<script src=\"b.js\" type=\"module\"></script>"
                         "<p class=\"cell wide\" onclick=\"start()\" style=\"color: var(--ink)\">start</p>"
                         "<a class=\"cell\" id=\"top\" href=\"#top\"></a>" "<script>" "start();" "</script>")
                (read-as "a.css" ":root { --ink: #222; }" ".cell { margin: 0; }" "#top { margin: 0; }")
                (read-as "a.js" "function start() {}")
                (read-as "b.js" "function start() {}")]
               {})
        counts (fn [id] (into {} (map (juxt :name :inbound-count)) (get-in built [:namespaces id :definitions])))]
    (is (= {"--ink" 1 ".cell" 2 "#top" 2} (counts "a.css")))
    (is (= {"start" 2} (counts "a.js")) "in an attribute and a script, not among the page's words")
    (is (= {"start" 0} (counts "b.js")) "a module keeps its names to itself")))

(deftest finds-what-a-file-says-it-is-for
  (let [doc-of (fn [path & lines] (:doc (languages/analyze-file path (string/join "\n" lines) {})))]
    (testing "a comment above the code, under a shebang, a license, and settings"
      (is (= "Draws the map,\ncell by cell."
             (doc-of "a.js" "#!/usr/bin/env node" "// Copyright (c) 2024 Someone" "" "/* eslint-disable no-var */" ""
                     "/**" " * @fileoverview Draws the map," " * cell by cell." " * @module map" " */" "" "import a from \"a\";")))
      (is (= "Draws.\n\nThen waits." (doc-of "a.sh" "#!/bin/bash" "# Draws." "#" "# Then waits." "" "ls"))))
    (testing "an include guard may stand before it"
      (is (= "A level." (doc-of "a.h" "#ifndef A_H" "#define A_H" "/* A level. */" "" "int a;"))))
    (testing "a docstring, before any comment"
      (is (= "Draws.\n\nSlowly.\n  Then stops."
             (doc-of "a.py" "#!/usr/bin/env python" "# Not this." "r\"\"\"Draws." "" "  Slowly." "    Then stops." "\"\"\"" "import a")))
      (is (= "Not this." (doc-of "a.py" "# Not this." "" "import a"))))
    (testing "a roxygen comment, up to its tags"
      (is (= "Draws the map." (doc-of "a.R" "#!/usr/bin/env Rscript" "#' Draws the map." "#'" "#' @param maze What to draw," "#'   if anything."
                                      "NULL" "library(stats)"))))
    (testing "a Rust file's own documentation, up to its next heading or example"
      (is (= "Levels\n\nWhat they hold."
             (doc-of "a.rs" "// Copyright 2026 Someone" "" "// Older compilers warn here." "#![allow(unused)]" "//! # Levels" "//!" "//! What they hold."
                     "//!" "//! ```" "//! draw();" "//! ```" "use std::fmt;")))
      (is (= "Levels." (doc-of "a.rs" "/*!" "Levels." "*/" "mod a;")))
      (is (nil? (doc-of "a.rs" "/// One level." "" "use a::b;")) "and not that of an item"))
    (testing "a page's description tag"
      (is (= "A map." (doc-of "a.html" "<!doctype html>" "<!-- Made by hand. -->" "<meta name=\"description\" content=\"A map.\">"))))
    (testing "a comment on the first definition is about that alone"
      (is (nil? (doc-of "a.js" "// Adds one." "function add(a) { return a + 1; }"))))
    (testing "a comment below code is about what follows it"
      (is (nil? (doc-of "a.css" ".a { margin: 0; }" "/* The rest. */"))))
    (is (nil? (doc-of "a.js" "// @ts-check" "// ==========" "run();")))
    (is (nil? (doc-of "a.js")))))

(deftest names-pages-of-other-languages-by-path
  (let [built (polyglot-snapshot)
        module (get-in built [:namespaces "src/eeg/filters.py"])]
    (is (= {:prefix "src/eeg/" :leaf "filters.py"} (scene/label-parts module)))
    (is (= ["src" "eeg"] (layers/folder-path module)))
    (is (= "Python module" (wording/kind-description module)))
    (is (= ["module" "modules"] (wording/unit-words built)))
    (is (= ["namespace" "namespaces"]
           (wording/unit-words {:namespaces {"app.core" (get-in built [:namespaces "app.core"])}})))
    (is (= "py" (scene/language-tag (scene/several-languages? built) module)))
    (is (= "↻ Cyclic import" (wording/cycle-heading (:severity (first (:cycles built))))))))
