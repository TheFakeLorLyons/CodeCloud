(ns codecloud.languages.java-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.names :as names]
            [codecloud.model.facts :as facts]
            [codecloud.model.snapshot :as snapshot]
            [codecloud.model.uses :as uses]
            [codecloud.presentation.definitions :as definitions]))

;; What the lexer reads

(defn- token-lines [lines]
  (lexer/tokenize-lines (catalog/lexicon-for :java) (vec lines)))

(defn- written
  "[kind text] of each token that isn't space."
  [& lines]
  (into [] (comp cat (remove #(= :space (first %)))) (token-lines lines)))

(defn- kind-of [word line]
  (some (fn [[kind text]] (when (= word text) kind)) (written line)))

(deftest lexes-words-that-are-reserved-only-in-places
  (is (= [[:special "record"] [:definition "Cell"] [:bracket "("] [:keyword "int"] [:text "x"] [:bracket ")"]] (written "record Cell(int x)")))
  (is (= [:special :special :special :special :special]
         [(kind-of "var" "var cell = next();")
          (kind-of "yield" "yield -1;")
          (kind-of "sealed" "sealed interface Side permits North {}")
          (kind-of "permits" "sealed interface Side permits North {}")
          (kind-of "when" "case Level level when level.open() -> 1;")]))
  (testing "and are names everywhere else"
    (is (= [:text :text :text :text :text]
           [(kind-of "record" "record.draw();")
            (kind-of "record" "if (record instanceof Cell cell)")
            (kind-of "var" "maze.var = 3;")
            (kind-of "yield" "yield = 2;")
            (kind-of "when" "when(maze.carve()).thenReturn(1);")]))))

(deftest lexes-annotations-and-the-types-that-declare-them
  (is (= [[:special "@interface"] [:definition "Hum"] [:bracket "{"] [:bracket "}"]] (written "@interface Hum {}")))
  (is (= [[:reader "@java.lang.Deprecated"] [:special "non-sealed"] [:special "class"] [:definition "North"]]
         (written "@java.lang.Deprecated non-sealed class North"))))

(deftest lexes-operators-whole
  (is (= [[:text "Level"] [:text "::"] [:text "draw"]] (written "Level::draw")))
  (is (= [[:text "größe$"] [:text ">="] [:text "b"] [:text "->"] [:text "c"]] (written "größe$ >= b -> c")))
  (is (= [[:text "List"] [:text "<"] [:text "List"] [:text "<"] [:text "Cell"] [:text ">"] [:text ">"]] (written "List<List<Cell>>"))
      "marks that close types stay apart"))

(deftest lexes-text-blocks
  (is (= [:text :text :string :string :string :text]
         (map first (written "note = \"\"\"" "  Say \"hello\". // no comment" "" "  \"\"\";"))))
  (is (= [[:string "'\"'"] [:text "+"] [:string "'\\''"]] (written "'\"' + '\\''"))))

;; What a file defines

(defn- read-lines [& lines]
  (let [file-facts (languages/analyze-file "Level.java" (string/join "\n" lines) {})]
    (is (empty? (facts/problems file-facts)))
    file-facts))

(defn- definitions-in [& lines]
  (mapv (juxt :name :kind :line :end-line) (:definitions (apply read-lines lines))))

(deftest finds-a-file's-types-and-members
  (is (= [["Level" :type 3 14]
          ["Level.width" :value 4 4] ["Level.height" :value 4 4]
          ["Level.halls" :value 5 5] ["Level.more" :value 5 5]
          ["Level.new" :function 6 6]
          ["Level.of" :function 7 7]
          ["Level.draw" :function 8 9]
          ["Level.Cell" :type 10 10] ["Level.Cell.x" :value 10 10] ["Level.Cell.new" :function 10 10]
          ["Level.Side" :type 11 11] ["Level.Side.NORTH" :value 11 11] ["Level.Side.SOUTH" :value 11 11] ["Level.Side.turned" :function 11 11]
          ["Level.Shape" :type 12 12] ["Level.Shape.area" :function 12 12]]
         (definitions-in "package maze;" "import java.util.Map;" "public final class Level<T extends Cell> {"
                         "  private int width, height = 3;"
                         "  Map<String, Cell[]> halls = new HashMap<String, Cell[]>(), more;"
                         "  Level(int width) { this.width = width; }"
                         "  static <T> Level<T> of(T... cells) { return new Level<>(3); }"
                         "  @Override" "  public String draw() { return width < 3 ? \"}\" : \"\"; }"
                         "  record Cell(@Deprecated int x) { Cell { } }"
                         "  enum Side { NORTH { int turn() { return 1; } }, SOUTH(2); Side turned() { return NORTH; } }"
                         "  interface Shape { default int area() { return 0; } }"
                         "  static { new Level(3); }" "}")))
  (testing "a test is one by its annotation, and a type within a method goes by the type around it"
    (is (= [["LevelTest" :type 1 4] ["LevelTest.draws" :test 2 3] ["LevelTest.Ring" :type 3 3] ["LevelTest.Ring.size" :value 3 3]]
           (definitions-in "class LevelTest {" "  @Test" "  void draws() { class Ring { int size; } new Ring(); }" "}"))))
  (testing "a field goes by the method of its name"
    (is (= [["Level" :type 1 1] ["Level.width" :function 1 1]] (definitions-in "class Level { private int width; int width() { return width; } }"))))
  (testing "annotations' own members, and code that is still being typed"
    (is (= [["Hum" :type 1 1] ["Hum.volts" :function 1 1]] (definitions-in "@interface Hum { int volts() default 3; }")))
    (is (= ["Level" "Level.draw"] (map first (definitions-in "class Level {" "  void draw( {" ""))))
    (is (= [] (definitions-in "class")))))

(deftest tells-what-is-private
  (is (= [["Level" false] ["Level.width" true] ["Level.draw" false]]
         (map (juxt :name :private?) (:definitions (read-lines "public class Level { private int width; void draw() {} }"))))))

(deftest weighs-what-complects
  (let [excesses (fn [body] (:excesses (first (:measured-forms (languages/analyze-file "Level.java" (str "class Level { void a() { " body " } }")
                                                                                       {:complection {:branches 3 :state 1 :asynchronous 1}})))))]
    (is (= {:branches 5} (excesses "if (a && b) { for (int x : y) { while (z) { } } } switch (c) { case 1: case 2: break; }"))
        "each case is a way through")
    (is (= {:branches 4} (excesses "a = b ? c : d; e = f ? g : h; i = j ? k : l; m = n ? o : p; List<?> q; Map<?, ? extends Cell> r;"))
        "a wildcard is none")
    (is (= {:asynchronous 2} (excesses "synchronized (this) { pool.submit(b); }")))))

(deftest says-what-a-file-is-for
  (let [doc (fn [& lines] (:doc (apply read-lines lines)))]
    (is (= "One floor of the maze.\n\nHolds a List<Cell> and its Theme."
           (doc "/* Copyright 2026 */" "package maze;" "" "import java.util.List;" "" "/**" " * One floor of the maze." " *" " * <p>Holds a {@code List<Cell>} and its {@link"
                " * Theme}." " *" " * <h2>Use</h2>" " * more" " * @author A" " */" "@Fancy" "public class Level {}"))
        "the comment above its first type, up to a heading")
    (is (= "Rooms." (doc "/** Rooms. */" "package maze;")))
    (is (nil? (doc "package maze;" "class Level {" "  /** Draws. */" "  void draw() {}" "}")))))

;; Names on a line

(deftest reads-the-names-a-line-writes
  (let [names-on (fn [line & lines]
                   (mapv #(str (:through %) "|" (:name %)) (second (first (names/names-on-lines :java (token-lines lines) #{line})))))]
    (is (= ["|Theme" "|Theme.new"] (names-on 0 "new Theme(3)")))
    (is (= ["|maze" "|maze.level" "maze.level.|Level" "maze.level.Level.|Cell"] (names-on 0 "maze.level.Level.Cell")))
    (testing "a bare name is of the type around it, or of the one that declares it"
      (is (= ["|Level.draw" "|Level.width" "|Level.MAX" "|x"]
             (names-on 2 "class Level {" "  int width; static final int MAX = 3; void f(int x) {" "    draw(width, MAX, x);" "}}")))
      (is (= ["|walls" "|Level.width"] (names-on 2 "class Level {" "  int width; void f(int[] walls) {" "    walls[width]++;" "}}")))
      (is (= ["Level.|Cell.at"] (names-on 1 "class Level { class Cell {" "  at();" "}}")))
      (is (= ["|NORTH"] (names-on 1 "class Level { void f() { switch (side) {" "  case NORTH:" "}}}"))))
    (testing "a variable's member is of the type it was declared with"
      (is (= ["|level" "|Level.draw"] (names-on 1 "void f(Level level) {" "  level.draw();")))
      (is (= ["|cell" "Level.|Cell.at"] (names-on 1 "var cell = new Level.Cell(3);" "cell.at();")))
      (is (= ["|Level.g" "|hall" "|Level.hall" "|Hall.dim"]
             (names-on 2 "class Level {" "  Hall hall; void f(Cell hall) {" "    g(hall, this.hall.dim());" "}}")) "a field has another type than a local of its name")
      (is (= ["|cells" "|List.size"] (names-on 1 "for (List<Cell> cells : halls) {" "cells.size();")))
      (is (= ["|y" "|x"] (names-on 1 "class Level { int y; void f() { int x = g(1, 2), y = 2;" "  y -= x;" "}}")) "one type can declare two")
      (is (= ["|Lost" "|lost" "|lost" "|Lost.turn"] (names-on 1 "switch (ending) {" "case Lost lost -> lost.turn();" "}")) "a pattern")
      (is (= ["|level" "|level.draw"] (names-on 1 "var level = new Level.Builder(3).build();" "level.draw();")) "what build returns is for the link")
      (is (= ["|level" "|level.draw"] (names-on 2 "void f(Level level) { }" "void g() {" "  level.draw();")) "unless that was in another method"))
    (testing "an annotation's elements are its own"
      (is (= ["|Found" "|Found.level" "|Found.by" "|Level.WIDTH"]
             (names-on 1 "class Level {" "@Found(level = 0, by = {\"\", WIDTH})" "int width; }"))))
    (testing "this, super, and what a call returns"
      (is (= ["|Level.draw" "|super.draw" "|Level.found" "|.draw"]
             (remove #{"|this" "|super"} (names-on 1 "class Level {" "this.draw(); super.draw(); found().draw();}")))))))

;; Where names lead

(defn- built
  "Of {path lines}."
  [files]
  (snapshot/build-snapshot (mapv (fn [[path lines]] (languages/analyze-file path (string/join "\n" lines) {})) files)
                           {:id "a" :label "a" :time 0}))

(defn- edges-in [snapshot]
  (into #{} (map (juxt :from :to)) (:edges snapshot)))

(defn- used-in
  "{definition uses} of those used, the page's own uses included."
  [snapshot id]
  (into {}
        (comp (map (juxt :name #(+ (:inbound-count %) (:local-count %)))) (remove (comp zero? second)))
        (get-in snapshot [:namespaces id :definitions])))

(defn- jump
  "[path line], by what the page and its imports say alone."
  [snapshot id written]
  ((juxt :path :line) (first (definitions/exact-choices snapshot id written 3))))

(def ^:private maze
  {"src/maze/Level.java" ["package maze;" "import java.util.*;" "import maze.look.Theme;" "import static maze.look.Lights.dim;"
                          "public class Level extends Drawing {"
                          "  static final int MAX = 3; Theme theme = new Theme(MAX);"
                          "  Level(int seed) { this.theme.paint(); dim(seed); super.draw(); draw(); }"
                          "  static Level of(int seed) { Level level = new Level(seed); level.cell().at(); return level; }"
                          "  Cell cell() { return new Cell(); }"
                          "  static class Cell { void at() { List<Level> all; } }" "}"]
   "src/maze/Drawing.java" ["package maze;" "abstract class Drawing {" "  void draw() { }" "  Drawing() { }" "}"]
   "src/maze/look/Theme.java" ["package maze.look;" "public record Theme(int wall) {" "  public void paint() { int wall = wall(); }" "  int wall() { return wall; }" "}"]
   "src/maze/look/Lights.java" ["package maze.look;" "public class Lights { public static void dim(int by) { } }"]
   "src/Main.java" ["import maze.Level;" "class Main { public static void main(String[] args) { Level.of(3).draw(); var cell = new Level.Cell(); cell.at(); } }"]})

(deftest a-name-leads-to-the-file-that-defines-it
  (let [snapshot (built maze)]
    (is (= #{["src/maze/Level.java" "src/maze/Drawing.java"] ["src/maze/Level.java" "src/maze/look/Theme.java"]
             ["src/maze/Level.java" "src/maze/look/Lights.java"] ["src/Main.java" "src/maze/Level.java"] ["src/Main.java" "src/maze/Drawing.java"]}
           (edges-in snapshot))
        "in its package without an import, and to a type that only a call returns")
    (is (= {"Drawing" 1 "Drawing.draw" 3} (used-in snapshot "src/maze/Drawing.java")) "an inherited member is of the type that has it")
    (is (= {"Level" 6 "Level.MAX" 1 "Level.new" 1 "Level.of" 1 "Level.theme" 1 "Level.cell" 1 "Level.Cell" 3 "Level.Cell.at" 2} (used-in snapshot "src/maze/Level.java")))
    (is (= {"Theme" 2 "Theme.paint" 1 "Theme.wall" 2} (used-in snapshot "src/maze/look/Theme.java")))
    (is (= {"Lights.dim" 1} (used-in snapshot "src/maze/look/Lights.java")))
    (is (= ["java.util"] (get-in snapshot [:namespaces "src/maze/Level.java" :external-requires])))
    (testing "and a jump goes there"
      (is (= ["src/maze/Level.java" 5] (jump snapshot "src/Main.java" "Level")))
      (is (= ["src/maze/Level.java" 8] (jump snapshot "src/Main.java" "Level.of")))
      (is (= ["src/maze/Level.java" 10] (jump snapshot "src/Main.java" "Level.Cell.at")))
      (is (= ["src/maze/Drawing.java" 3] (jump snapshot "src/maze/Level.java" "super.draw")))
      (is (= ["src/maze/Drawing.java" 3] (jump snapshot "src/maze/Level.java" "Level.draw")))
      (is (= ["src/maze/look/Lights.java" 2] (jump snapshot "src/maze/Level.java" "Level.dim")) "a static import, read as the type's own")
      (is (= [nil nil] (jump snapshot "src/maze/Level.java" "List"))))))

(deftest what-a-declaration-says-leads-on
  (let [snapshot (built {"a/Grid.java" ["package a;" "class Grid { int size() { return 0; } }"]
                         "a/Maze.java" ["package a;" "class Maze extends Grid { static Maze carve() { return null; } }"]
                         "a/Found.java" ["package a;" "@interface Found { int level(); }"]
                         "a/Level.java" ["package a;" "record Level(java.util.Map<String, Long> numbers, @Found(level = 3) Maze maze) {"
                                         "  int size() { return maze.size(); }"
                                         "  static void f() { var carved = Maze.carve(); var same = carved; same.size(); }" "}"]})]
    (is (= ["Level" "Level.numbers" "Level.maze" "Level.size" "Level.f"]
           (map :name (get-in snapshot [:namespaces "a/Level.java" :definitions]))) "a comma within <> parts no record's names")
    (is (= {"Grid.size" 2} (select-keys (used-in snapshot "a/Grid.java") ["Grid.size"])) "a field's type inherits it, and so does what var is")
    (is (= {"Maze.carve" 1} (select-keys (used-in snapshot "a/Maze.java") ["Maze.carve"])) "called once, however often its value is used")
    (is (= {"Found" 1 "Found.level" 1} (used-in snapshot "a/Found.java")))
    (is (= ["a/Grid.java" 2] (jump snapshot "a/Level.java" "Maze.size")))
    (is (= ["a/Found.java" 2] (jump snapshot "a/Level.java" "Found.level")))))

(deftest types-of-one-name-stay-apart
  (testing "by package, and by what they are nested in"
    (let [snapshot (built {"src/a/Level.java" ["package a;" "class Level { static class Builder { void add() { } } }"]
                           "src/b/Level.java" ["package b;" "class Level { static class Builder { void add() { } } }"]
                           "src/b/Hall.java" ["package b;" "class Hall { static class Builder { Level.Builder inner; void add() { inner.add(); add(); } } }"]
                           "src/c/Room.java" ["package c;" "import a.Level;" "class Room { Level.Builder one; b.Level.Builder two; void f() { one.add(); two.add(); } }"]})]
      (is (= #{["src/b/Hall.java" "src/b/Level.java"] ["src/c/Room.java" "src/a/Level.java"] ["src/c/Room.java" "src/b/Level.java"]} (edges-in snapshot)))
      (is (= {"Level.Builder.add" 1} (select-keys (used-in snapshot "src/a/Level.java") ["Level.Builder.add"])))
      (is (= {"Level.Builder.add" 2} (select-keys (used-in snapshot "src/b/Level.java") ["Level.Builder.add"])))
      (is (= {"Hall.Builder.add" 1} (select-keys (used-in snapshot "src/b/Hall.java") ["Hall.Builder.add"])))
      (is (= ["src/b/Level.java" 2] (jump snapshot "src/b/Hall.java" "Level.Builder")))
      (is (= ["src/b/Hall.java" 2] (jump snapshot "src/b/Hall.java" "Hall.Builder")))))
  (testing "files without a package share only their folder"
    (is (= #{["one/Main.java" "one/Level.java"] ["two/Main.java" "two/Level.java"]}
           (edges-in (built {"one/Main.java" ["class Main { Level level; }"] "one/Level.java" ["class Level { }"]
                             "two/Main.java" ["class Main { Level level; }"] "two/Level.java" ["class Level { }"] "three/Main.java" ["class Main { Level level; }"]}))))))

(deftest locals-are-no-uses
  (is (= {"Level.f" 0 "Level" 0 "Level.width" 1 "Level.x" 0}
         (let [snapshot (built {"Level.java" ["class Level { int width, x;" "  void f(int x) { int width = x; g(width, y -> y + x); }" "  int g() { return width; } }"]})]
           (into {} (map (juxt :name :local-count)) (remove #(= "Level.g" (:name %)) (get-in snapshot [:namespaces "Level.java" :definitions])))))))

(deftest types-that-extend-each-other-settle
  (is (= #{["A.java" "B.java"] ["B.java" "A.java"]}
         (edges-in (built {"A.java" ["class A extends B { void f() { missing(); B.missing(); } }"] "B.java" ["class B extends A { }"]})))))

(deftest an-edit-leads-names-as-a-fresh-start-does
  (let [edited (assoc maze "src/maze/Drawing.java" ["package maze;" "abstract class Drawing {" "" "  void paint() { }" "}"])
        others {"Unrelated.java" ["class Unrelated { }"]}
        plain (fn [snapshot] (select-keys snapshot [:namespaces :edges :cycles]))]
    (built maze)
    (let [after-edit (plain (built edited))]
      (built others)
      (is (= (plain (built edited)) after-edit)))))

(deftest lists-each-use
  (let [lines ["class Level {" "  @Override" "  void draw() { draw(); this.draw(); }" "  void f(Level level, Hall hall) { level.draw(); hall.draw(); }" "}"]]
    (is (= [[4 42]]
           (mapv (juxt :line :column)
                 (uses/places {:path "Level.java" :language :java :text (string/join "\n" lines)} {:kind :file :language :java}
                              {:name "Level.draw" :path "Level.java" :line 2 :end-line 3}))))))
