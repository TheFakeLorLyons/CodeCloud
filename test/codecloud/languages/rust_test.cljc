(ns codecloud.languages.rust-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.languages :as languages]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]
            [codecloud.languages.names :as names]
            [codecloud.model.facts :as facts]
            [codecloud.model.snapshot :as snapshot]
            [codecloud.model.uses :as uses]
            [codecloud.presentation.definitions :as definitions]))

;; What the lexer reads

(defn- token-lines [lines]
  (lexer/tokenize-lines (catalog/lexicon-for :rust) (vec lines)))

(defn- written
  "[kind text] of each token that isn't space."
  [& lines]
  (into [] (comp cat (remove #(= :space (first %)))) (token-lines lines)))

(defn- kinds [& lines]
  (distinct (map first (apply written lines))))

(deftest lexes-comments-that-hold-comments
  (is (= [:comment :special :definition :bracket] (kinds "/* a /* b */ still" "*/ fn f()")))
  (is (= [:comment] (kinds "/** Doc */" "/*! For the file" "*/" "/***/" "//! x"))))

(deftest lexes-strings-of-every-kind
  (is (= [:string] (kinds "r#\"a \"quoted\" word\"#")))
  (is (= [:string] (kinds "br##\"first \"# line" "last\"##")) "across lines")
  (is (= [[:string "b"] [:string "\"x\""] [:text ","] [:string "b'\\n'"]] (written "b\"x\", b'\\n'")))
  (is (= [:string] (kinds "'\\x41' '\\'' '\\\\' '\\u{1F980}' 'é' '\"'")))
  (is (= [:string] (kinds "'\uD83E\uDD80'")) "a character outside the basic plane")
  (testing "and lifetimes, labels, and raw names are none"
    (is (= [[:text "&"] [:reader "'a"] [:keyword "str"]] (written "&'a str")))
    (is (= [[:reader "'outer"] [:text ":"] [:special "loop"]] (written "'outer: loop")))
    (is (= [[:text "r#type"] [:text "::"] [:text "new"]] (written "r#type::new")))))

(deftest lexes-numbers-beside-dots
  (is (= [[:number "0"] [:text ".."] [:number "10"]] (written "0..10")))
  (is (= [[:number "1"] [:text "..="] [:text "n"]] (written "1..=n")))
  (is (= [[:text "x"] [:text "."] [:number "0"] [:text "."] [:text "max"]] (written "x.0.max")))
  (is (= [[:number "1u8"] [:text ","] [:number "1e-3f64"] [:text ","] [:number "0xff_u32"] [:text ","] [:number "2.5"] [:text ","] [:number "1_000."]]
         (written "1u8, 1e-3f64, 0xff_u32, 2.5, 1_000."))))

(deftest lexes-words-that-are-reserved-only-in-places
  (is (= [[:special "union"] [:definition "Bits"] [:bracket "{"]] (written "union Bits {")))
  (is (= [[:text "a"] [:text "."] [:text "union"] [:bracket "("]] (written "a.union(")))
  (is (= [[:text "read"] [:bracket "("] [:bracket ")"] [:text "."] [:special "await"] [:text "?"]] (written "read().await?")))
  (is (= [[:special "macro_rules!"] [:definition "level"]] (written "macro_rules! level")))
  (is (= [[:reader "level!"] [:bracket "("] [:text "a"] [:text "!="] [:text "b"] [:bracket ")"]] (written "level!(a != b)")))
  (is (= [[:text "Vec"] [:text "<"] [:text "Vec"] [:text "<"] [:keyword "u8"] [:text ">"] [:text ">"]] (written "Vec<Vec<u8>>"))
      "marks that close types stay apart"))

;; What a file defines

(defn- read-lines [& lines]
  (let [file-facts (languages/analyze-file "src/a.rs" (string/join "\n" lines) {})]
    (is (nil? (:parse-error file-facts)))
    (is (empty? (facts/problems file-facts)))
    file-facts))

(defn- definitions-in [& lines]
  (mapv (juxt :name :kind :line :end-line) (:definitions (apply read-lines lines))))

(deftest finds-a-file's-items
  (is (= [["carve" :function 1 3] ["Level" :type 4 5] ["Point" :type 6 6] ["Cell" :type 7 7] ["Bits" :type 8 8]
          ["Rows" :type 9 9] ["SIZE" :value 10 10] ["SEED" :value 11 11] ["level!" :macro 12 12]]
         (definitions-in "pub(crate) async unsafe fn carve<const N: usize>(x: [u8; N]) -> impl Fn(u8) -> u8" "where u8: Copy {" "  fn inner() {} }"
                         "#[derive(Debug)]" "pub struct Level { cells: Vec<u8> }" "struct Point(u8, u8);" "enum Cell { Wall, Floor(u8) }"
                         "#[repr(C)] union Bits { a: u8 }" "type Rows = Vec<u8>;" "const SIZE: [u8; { 1 + 1 }] = [1; 2];" "static mut SEED: u32 = 3;"
                         "macro_rules! level { () => { fn hidden() {} } }" "const _: () = ();" "use std::fmt;")))
  (testing "with what traits and impls hold, named by the type"
    (is (= [["Draw" :type 1 1] ["Draw::WIDE" :value 1 1] ["Draw::draw" :function 1 1] ["Level::new" :function 2 2] ["Level::draw" :function 3 3]
            ["Draw::draw" :function 4 4] ["Level::fmt" :function 5 5]]
           (definitions-in "pub trait Draw { type Out; const WIDE: bool = true; fn draw(&self); }" "impl<T: Into<u8>> Level<T> { pub fn new() -> Self { Self } }"
                           "impl<'a, T> Draw for &'a crate::level::Level<T> { type Out = u8; fn draw(&self) {} }" "impl Draw for () { fn draw(&self) {} }"
                           "impl<F> fmt::Debug for Level<F> where F: for<'a> Fn(&'a u8) { fn fmt(&self) {} }"))
        "a type without a name goes by the trait"))
  (testing "tests, modules in braces, and what macros and extern blocks hold"
    (is (= [["tests::helper" :function 1 1] ["tests::draws" :test 2 2] ["quick" :function 4 4] ["LOCAL" :value 5 5] ["puts" :function 6 6]]
           (definitions-in "mod tests { #![allow(unused)] use super::*; fn helper() {}" "#[tokio::test(flavor = \"x\")] async fn draws() {} }" "mod elsewhere;"
                           "cfg_if! { if #[cfg(unix)] { fn quick() {} } }" "thread_local! { static LOCAL: u8 = 1; }" "unsafe extern \"C\" { fn puts(s: *const u8); }")))))

(deftest tells-what-is-private
  (is (= {"a" true "b" false "c" false "Level::d" true "Level::e" false "Level::f" false}
         (into {} (map (juxt :name :private?))
               (:definitions (read-lines "fn a() {}" "pub fn b() {}" "pub(crate) fn c() {}" "impl Level { fn d() {} pub fn e() {} }" "impl Draw for Level { fn f() {} }"))))))

(deftest weighs-what-complects
  (let [excesses (fn [& lines] (:excesses (first (:measured-forms (apply read-lines lines)))))]
    (is (nil? (excesses "fn a() { let f = |x| x + 1; b(); }")))
    (is (= {:branches 9} (excesses "fn a() { match x { 1 => b(), 2 => c(), 3 | 4 if y => e(), 5 => f(), _ => d() }" "if a { for x in y { while z {} } } }"))
        "each arm of a match is a way through")
    (is (= {:asynchronous 3} (excesses "async fn a() { b().await?; tokio::spawn(c()); tokio::task::spawn_blocking(d); }")))
    (is (= {:state 4} (excesses "fn a() { unsafe { SEED += 1; } level.lock(); SEED.fetch_add(1); STATE.with(|s| s.borrow_mut().push(1)); }")))))

;; Names on a line

(deftest reads-the-names-a-line-writes
  (let [names-on (fn [line & lines]
                   (mapv #(str (:through %) "|" (:name %)) (second (first (names/names-on-lines :rust (token-lines lines) #{line})))))]
    (is (= ["|level::" "level::|Level" "level::|Level::new" "|x"] (names-on 0 "level::Level::new(x)")))
    (is (= ["|level" "|level.draw"] (names-on 0 "level.draw()")) "a local is no module")
    (testing "a use statement, however long"
      (is (= ["crate::level::|Level" "crate::level::|Theme" "|Look"] (names-on 2 "use crate::{maze, level::{" "  self," "  Level, Theme as Look," "}};"))))
    (testing "self and Self within an impl"
      (is (= ["|Level::carve" "|self.seed"] (names-on 2 "impl<T> Draw for Level<T> {" "  fn draw(&self) {" "    self.carve(self.seed);" "}}")))
      (is (= "|Level::SIZE" (last (names-on 0 "impl Level { fn f() { Self::SIZE } }")))))
    (testing "type arguments and casts"
      (is (= "|Ring::new" (last (names-on 0 "Ring::<u8>::new()"))))
      (is (= "|Draw::draw" (last (names-on 0 "<level::Level as Draw>::draw()")))))
    (testing "modules declared, and macros"
      (is (= ["|level::"] (names-on 0 "pub mod level;")))
      (is (= ["|level!" "|x"] (names-on 0 "level!(x)"))))))

;; A cloud of files

(defn- built
  "Of {path lines}."
  [files]
  (snapshot/build-snapshot (mapv (fn [[path lines]] (languages/analyze-file path (string/join "\n" lines) {})) files)
                           {:id "a" :label "a" :time 0}))

(defn- edges-in [snapshot]
  (into #{} (map (juxt :from :to)) (:edges snapshot)))

(defn- used-in
  "{definition uses}, the page's own included."
  [snapshot id]
  (into {} (map (juxt :name #(+ (:inbound-count %) (:local-count %)))) (get-in snapshot [:namespaces id :definitions])))

(defn- jump
  "[path line]."
  [snapshot id written]
  ((juxt :path :line) (first (definitions/choices snapshot id written 3))))

(defn- outside [snapshot id]
  (get-in snapshot [:namespaces id :external-requires]))

(def ^:private crate
  {"Cargo.toml" ["[package]" "name = \"mini-rooms\"" "edition = \"2021\""]
   "src/lib.rs" ["pub mod level;" "mod maze;" "pub mod prelude;" "pub use level::theme::Theme;" "pub use maze::carve as dig;"]
   "src/prelude.rs" ["pub use crate::level::Level;" "pub use super::Theme;"]
   "src/maze.rs" ["use rand::Rng;" "pub struct Maze;" "pub fn carve(width: usize) -> Maze { Maze }"]
   "src/level/mod.rs" ["use std::collections::HashMap;" "use crate::maze::{self, Maze};" "pub mod theme;" "pub struct Level { maze: Maze }"
                       "impl Level { pub fn new() -> Self { let maze = maze::carve(3); Self::check(&maze); Self { maze } }" "  fn check(maze: &Maze) {} }"]
   "src/level/theme.rs" ["pub struct Theme;" "impl super::Level { pub fn repaint(&self) { self.check(); } }"]
   "src/main.rs" ["use mini_rooms::prelude::*;" "fn main() { let level = Level::new(); level.repaint(); mini_rooms::dig(2); let _ = Theme; }"]})

(deftest a-path-leads-to-the-file-that-defines-what-it-names
  (let [snapshot (built crate)]
    (is (= #{["src/lib.rs" "src/level/mod.rs"] ["src/lib.rs" "src/maze.rs"] ["src/lib.rs" "src/prelude.rs"] ["src/lib.rs" "src/level/theme.rs"]
             ["src/prelude.rs" "src/level/mod.rs"] ["src/prelude.rs" "src/level/theme.rs"]
             ["src/level/mod.rs" "src/maze.rs"] ["src/level/mod.rs" "src/level/theme.rs"] ["src/level/theme.rs" "src/level/mod.rs"]
             ["src/main.rs" "src/lib.rs"] ["src/main.rs" "src/prelude.rs"] ["src/main.rs" "src/level/mod.rs"]
             ["src/main.rs" "src/maze.rs"] ["src/main.rs" "src/level/theme.rs"]}
           (edges-in snapshot))
        "through the modules that pass it on, and to the library of another crate")
    (is (= {"Maze" 4 "carve" 2} (used-in snapshot "src/maze.rs")) "by its own name, by another, and beside a local called maze")
    (is (= {"Level" 3 "Level::new" 1 "Level::check" 2} (used-in snapshot "src/level/mod.rs")) "self and Self name the member and not the type")
    (is (= {"Theme" 1 "Level::repaint" 0} (used-in snapshot "src/level/theme.rs")) "a method on a value stays uncounted")
    (testing "crates from elsewhere are listed by the module"
      (is (= ["std::collections"] (outside snapshot "src/level/mod.rs")))
      (is (= ["rand"] (outside snapshot "src/maze.rs"))))
    (testing "and a jump goes there"
      (is (= ["src/maze.rs" 3] (jump snapshot "src/level/mod.rs" "maze::carve")))
      (is (= ["src/maze.rs" 3] (jump snapshot "src/main.rs" "mini_rooms::dig")))
      (is (= ["src/maze.rs" 1] (jump snapshot "src/lib.rs" "maze::")) "to the first line for a module")
      (is (= ["src/lib.rs" 1] (jump snapshot "src/main.rs" "mini_rooms::")))
      (is (= ["src/level/mod.rs" 5] (jump snapshot "src/main.rs" "Level::new")))
      (is (= ["src/level/theme.rs" 2] (jump snapshot "src/main.rs" "level.repaint")) "by the method's name on a value")
      (is (= ["src/level/theme.rs" 2] (jump snapshot "src/level/mod.rs" "self.repaint")))
      (is (= [nil nil] (jump snapshot "src/level/mod.rs" "HashMap")))))
  (testing "a name from a module inside a file isn't the file's own of that name"
    (let [snapshot (built {"src/lib.rs" ["pub mod maze;" "mod level;"]
                           "src/maze.rs" ["pub struct Ring;" "pub mod inner {" "  pub struct Ring;" "  impl Ring { pub fn new() {} }" "}"]
                           "src/level.rs" ["use crate::maze::inner::Ring;" "fn f() { Ring::new(); }"]})]
      (is (= ["src/maze.rs" 3] (jump snapshot "src/level.rs" "Ring")))
      (is (= ["src/maze.rs" 4] (jump snapshot "src/level.rs" "Ring::new"))))))

(deftest locals-are-no-uses
  (let [uses-of-carve (fn [& lines] (get (used-in (built {"src/lib.rs" (into ["fn carve() {}"] lines)}) "src/lib.rs") "carve"))]
    (is (= 1 (uses-of-carve "fn f() { let carve = carve(); carve; { carve } }")) "a let starts after its own value")
    (is (= 1 (uses-of-carve "fn f() { { let carve = 1; carve; } carve() }")) "and ends with its block")
    (is (= 0 (uses-of-carve "fn f(carve: u8, (a, b): (u8, u8)) { carve }")))
    (is (= 1 (uses-of-carve "fn f() { xs.map(|carve| carve + 1); carve }")))
    (is (= 1 (uses-of-carve "fn f() { x | carve | y }")) "a bitwise or opens no closure")
    (is (= 0 (uses-of-carve "fn f() { for carve in 0..3 { carve } if let Some(carve) = x { carve } while let Ok(carve) = x { carve } }")))
    (is (= 1 (uses-of-carve "fn f() { match x { Some(carve) if carve > 1 => carve, Level { a: carve, .. } => carve, _ => carve } }")))
    (is (= 1 (uses-of-carve "fn f() { let Some(carve) = x else { return carve }; carve }")))
    (is (= 0 (uses-of-carve "fn f() { x.carve; Level { carve: 1 }; } #[carve] struct A { carve: u8 }")) "nor are fields and attributes")
    (is (= 2 (uses-of-carve "fn f() { println!(\"{}\", carve()); vec![carve] }")) "what a macro is given is read")))

(deftest modules-are-found-as-the-compiler-finds-them
  (testing "beside a file, under it, and where an attribute says"
    (let [snapshot (built {"src/main.rs" ["mod maze;" "#[path = \"odd/place.rs\"]" "mod level;" "mod inside { pub mod deep; }"]
                           "src/maze.rs" ["mod rows;" "use super::level::LOBBY;"]
                           "src/maze/rows.rs" ["use super::super::level;" "fn f() { level::LOBBY; crate::inside::deep::dive(); }"]
                           "src/odd/place.rs" ["pub const LOBBY: u8 = 1;"]
                           "src/inside/deep.rs" ["pub fn dive() {}"]
                           "src/bin/lone.rs" ["fn f() { crate::level::LOBBY }"]})]
      (is (= #{["src/main.rs" "src/maze.rs"] ["src/main.rs" "src/odd/place.rs"] ["src/main.rs" "src/inside/deep.rs"] ["src/maze.rs" "src/maze/rows.rs"]
               ["src/maze.rs" "src/odd/place.rs"] ["src/maze/rows.rs" "src/odd/place.rs"] ["src/maze/rows.rs" "src/inside/deep.rs"]}
             (edges-in snapshot))
          "and a file no module declares is a crate of its own")
      (is (= {"LOBBY" 1} (used-in snapshot "src/odd/place.rs")))))
  (testing "one for each platform, the first taking the uses"
    (let [snapshot (built {"src/lib.rs" ["#[cfg(unix)] #[path = \"unix.rs\"] mod imp;" "#[cfg(windows)] #[path = \"windows.rs\"] mod imp;"
                                         "#[cfg_attr(target_os = \"macos\", path = \"mac.rs\")] mod sound;" "fn f() { imp::start(); sound::beep(); }"]
                           "src/unix.rs" ["pub fn start() {}"]
                           "src/windows.rs" ["pub fn start() { super::sound::beep(); }"]
                           "src/mac.rs" ["pub fn beep() { crate::imp::start(); }"]
                           "src/sound.rs" ["pub fn beep() {}"]})]
      (is (= #{["src/lib.rs" "src/unix.rs"] ["src/lib.rs" "src/windows.rs"] ["src/lib.rs" "src/mac.rs"] ["src/lib.rs" "src/sound.rs"]
               ["src/windows.rs" "src/sound.rs"] ["src/mac.rs" "src/unix.rs"]}
             (edges-in snapshot)))
      (is (= {"start" 2} (used-in snapshot "src/unix.rs")))))
  (testing "a file that only a macro declares, by the folder it is in"
    (let [snapshot (built {"tests/all/main.rs" ["automod::dir!(\"tests/all\");"]
                           "tests/all/help.rs" ["use super::utils;" "#[test] fn helps() { utils::check(1); crate::utils::check(2); }"]
                           "tests/all/utils.rs" ["pub fn check(x: u8) {}"]
                           "tests/all/tool.rs" ["mod utils { pub fn check(x: u8) {} }" "fn main() { crate::utils::check(3); }"]})]
      (is (= {"check" 2} (used-in snapshot "tests/all/utils.rs")) "but one with a main is a program of its own")
      (is (= #{["tests/all/help.rs" "tests/all/utils.rs"]} (edges-in snapshot)))))
  (testing "crates of one workspace, by the names their manifests give"
    (let [snapshot (built {"Cargo.toml" ["[workspace]" "members = [\"a\", \"b\"]" "[workspace.dependencies]" "dice = { package = \"b-rolls\", path = \"b\" }"]
                           "a/Cargo.toml" ["[package]" "name = \"a\"" "edition.workspace = true" "[dependencies]" "dice = { workspace = true }"]
                           "a/src/main.rs" ["fn main() { dice::roll(); serde::ser::to(1); }"]
                           "b/Cargo.toml" ["[package]" "name = \"b-rolls\"" "edition = \"2021\"" "[lib]" "path = \"code/rolls.rs\""]
                           "b/code/rolls.rs" ["pub fn roll() {}"]
                           "b/tests/all.rs" ["use b_rolls::roll;" "#[test] fn rolls() { roll(); }"]})]
      (is (= #{["a/src/main.rs" "b/code/rolls.rs"] ["b/tests/all.rs" "b/code/rolls.rs"]} (edges-in snapshot)))
      (is (= {"roll" 2} (used-in snapshot "b/code/rolls.rs")))
      (is (= ["serde::ser"] (outside snapshot "a/src/main.rs")))))
  (testing "paths from the crate's start, as before the 2018 edition"
    (let [files {"Cargo.toml" ["[package]" "name = \"old\""] "src/lib.rs" ["mod a;" "mod b;"] "src/a.rs" ["use b::roll;"] "src/b.rs" ["pub fn roll() {}"]}]
      (is (contains? (edges-in (built files)) ["src/a.rs" "src/b.rs"]))
      (is (not (contains? (edges-in (built (update files "Cargo.toml" conj "edition = \"2021\""))) ["src/a.rs" "src/b.rs"]))))))

(deftest reads-what-a-manifest-says-of-names
  (let [manifest (fn [& lines] (:manifest (languages/analyze-file "a/Cargo.toml" (string/join "\n" lines) {})))]
    (is (= {:kind :cargo :name "a-b" :library-name "ab" :library-path "code/ab.rs" :first-edition? false
            :renames {"dice" "rand" "old_dice" "rand" "maze" "maze-core"}}
           (manifest "[package] # name = \"no\"" "name = 'a-b'" "edition = \"2021\"" "authors = [" "  \"Someone\"]" "[lib]" "name = \"ab\"" "path = \"code/ab.rs\""
                     "[dependencies]" "serde = \"1\"" "dice = { version = \"0.8\", package = \"rand\" }" "# gone = { package = \"none\" }"
                     "[target.'cfg(unix)'.dev-dependencies]" "old-dice = { package = \"rand\" }" "[dependencies.maze]" "package = \"maze-core\"")))
    (is (:first-edition? (manifest "[package]" "name = \"old\"")) "one that names no edition is from 2015")
    (is (nil? (:name (manifest "[workspace]" "members = [\"a\"]"))))))

(deftest names-that-stand-side-by-side-stay-apart
  (testing "a function and the module it is passed on from"
    (let [snapshot (built {"src/main.rs" ["mod flags;" "fn main() { flags::parse(); flags::parse::check(); }"]
                           "src/flags/mod.rs" ["mod parse;" "pub use parse::parse;"]
                           "src/flags/parse.rs" ["pub fn parse() {}" "pub fn check() {}"]})]
      (is (= {"parse" 1 "check" 1} (used-in snapshot "src/flags/parse.rs")))
      (is (= ["src/flags/parse.rs" 1] (jump snapshot "src/main.rs" "flags::parse")))))
  (testing "a test's module and the file around it"
    (let [snapshot (built {"src/lib.rs" ["fn carve() {}" "mod tests {" "  use super::*;" "  fn helper() { carve() }" "  #[test] fn carves() { helper(); super::carve(); } }"]})]
      (is (= {"carve" 2 "tests::helper" 1 "tests::carves" 0} (used-in snapshot "src/lib.rs"))))))

(deftest modules-that-pass-everything-on-settle
  (let [snapshot (built {"src/lib.rs" ["mod a;" "mod b;" "mod c;" "pub use a::*;" "fn f() { deep(); missing(); }"]
                         "src/a.rs" ["pub use crate::b::*;" "pub use crate::*;"]
                         "src/b.rs" ["pub use super::a::*;" "pub use c::*;" "use crate::c;"]
                         "src/c.rs" ["pub use crate::a::*;" "pub fn deep() {}" "pub use self::deep as deeper;" "use crate::b::gone; use crate::a::gone as gone;"]})]
    (is (= {"deep" 1} (used-in snapshot "src/c.rs")) "though they pass one another on in a ring")))

(deftest an-edit-leads-paths-as-a-fresh-start-does
  (let [read-file (fn [[path lines]] (languages/analyze-file path (string/join "\n" lines) {}))
        facts-of (fn [files] (into {} (map (juxt key read-file)) files))
        files {"src/lib.rs" ["mod maze;" "mod level;" "pub use maze::carve;" "fn f() { carve(1); level::draw(); }"]
               "src/maze.rs" ["pub fn carve(x: u8) {}" "pub struct Maze;"]
               "src/level.rs" ["use crate::carve;" "pub fn draw() { carve(1); }"]}
        elsewhere (vals (facts-of {"src/main.rs" ["mod other;"] "src/other.rs" []}))
        linked #(languages/linked (vec %) [])]
    (doseq [[change path lines] [["an edit within a function" "src/level.rs" ["use crate::carve;" "" "pub fn draw() { carve(1); carve(2); }"]]
                                 ["lines that move" "src/maze.rs" ["" "" "pub fn carve(x: u8) {}" "pub struct Maze;"]]
                                 ["a name that goes" "src/maze.rs" ["pub struct Maze;"]]
                                 ["a use that leads elsewhere" "src/lib.rs" ["mod maze;" "mod level;" "pub use level::draw as carve;" "fn f() { carve(1); }"]]
                                 ["a module that goes" "src/lib.rs" ["mod maze;" "pub use maze::carve;"]]
                                 ["an impl of another type" "src/level.rs" ["use crate::maze::Maze;" "impl Maze { fn draw() {} }" "fn g() { Maze::draw(); }"]]]]
      (let [before (facts-of files)
            after (merge before (facts-of {path lines}))
            fresh (do (linked elsewhere) (linked (vals after)))]
        (linked elsewhere)
        (linked (vals before))
        (is (= fresh (linked (vals after))) change)))
    (testing "and a file that comes or goes"
      (let [facts (facts-of files)
            fewer (dissoc facts "src/maze.rs")
            fresh (do (linked elsewhere) (linked (vals fewer)))]
        (linked (vals facts))
        (is (= fresh (linked (vals fewer))))))))

(deftest macros-reach-across-their-crate
  (let [snapshot (built {"src/lib.rs" ["#[macro_use] mod macros;" "mod maze;"]
                         "src/macros.rs" ["macro_rules! passage { ($x:expr) => { $crate::maze::carve($x); carve(1) } }"]
                         "src/maze.rs" ["pub fn carve(x: u8) { passage!(x) }"]
                         "tests/other.rs" ["fn f() { passage!(1) }"]})]
    (is (= {"passage!" 1} (used-in snapshot "src/macros.rs")))
    (is (= {"carve" 1} (used-in snapshot "src/maze.rs")) "and what one writes is sure only after $crate")
    (is (= ["src/macros.rs" 1] (jump snapshot "src/maze.rs" "passage!"))))
  (testing "and from the crate's own name, whatever file defines them"
    (let [snapshot (built {"Cargo.toml" ["[workspace]"]
                           "rooms/Cargo.toml" ["[package]" "name = \"rooms\"" "edition = \"2021\""]
                           "rooms/src/lib.rs" ["pub use rooms_core::*;"]
                           "rooms/tests/one.rs" ["use rooms::{hall, Level};" "#[macro_use] mod common;" "fn f() { hall!(1); rooms::hall!(2); shared!(Level); }"]
                           "rooms/tests/two.rs" ["#[macro_use]" "mod common;" "fn f() { shared!(1); }"]
                           "rooms/tests/common/mod.rs" ["macro_rules! shared { ($x:expr) => {} }"]
                           "core/Cargo.toml" ["[package]" "name = \"rooms-core\"" "edition = \"2021\""]
                           "core/src/lib.rs" ["#[macro_use] mod macros;" "pub struct Level;"]
                           "core/src/macros.rs" ["#[macro_export]" "macro_rules! hall { ($x:expr) => {} }"]})]
      (is (= {"hall!" 2} (used-in snapshot "core/src/macros.rs")))
      (is (= {"shared!" 2} (used-in snapshot "rooms/tests/common/mod.rs")) "and in each test that shares them")
      (is (= ["core/src/macros.rs" 1] (jump snapshot "rooms/tests/one.rs" "hall!"))))))

(deftest a-name-only-a-macro-makes-still-draws-its-line
  (let [snapshot (built {"src/lib.rs" ["mod reads;" "mod io;"] "src/reads.rs" ["make!(ReadU8);"] "src/io.rs" ["use crate::reads::ReadU8;"]})]
    (is (contains? (edges-in snapshot) ["src/io.rs" "src/reads.rs"]))))

(deftest members-count-by-the-type-that-holds-them
  (let [snapshot (built {"src/lib.rs" ["pub struct Level;" "pub trait Draw { fn draw(&self); }" "impl Draw for Level { fn draw(&self) { self.paint(); self.width; Self::paint(); } }"
                                       "impl Level { fn paint(&self) {} }" "fn f() { <Level as Draw>::draw(&x); Level::draw(&x); Vec::<Level>::new(); }" "enum Cell { Level, Other }"
                                       "fn g() -> Cell { Cell::Other }" "const HALL: Level = Level;"]})]
    (is (= {"Level" 7 "Draw" 2 "Draw::draw" 1 "Level::draw" 1 "Level::paint" 2 "Cell" 2 "f" 0 "g" 0 "HALL" 0} (used-in snapshot "src/lib.rs")))
    (is (= ["src/lib.rs" 6] (jump snapshot "src/lib.rs" "Cell::Other")) "a variant leads to its enum"))
  (testing "and by another name for the type, or from another file"
    (let [snapshot (built {"src/lib.rs" ["mod level;" "mod paint;" "pub type Hall<T = Ring> = level::Level<T>;" "type Lobby = Hall;" "type Ring = Ring;" "type Pair = (Hall, u8);"
                                         "fn f() { Hall::new(); Lobby::new(); Ring::new(); Pair::new(); level::Level::repaint(); }"]
                           "src/level.rs" ["pub struct Level<T>(T);" "pub struct Other;" "impl Other { pub fn new() {} }" "impl<T> Level<T> {" "  pub fn new() {}" "}"]
                           "src/paint.rs" ["impl<T> super::level::Level<T> { pub fn repaint() {} }" "fn g() { crate::Hall::new(); }"]})]
      (is (= {"Level" 4 "Level::new" 3 "Other" 1 "Other::new" 0} (used-in snapshot "src/level.rs")))
      (is (= ["src/level.rs" 5] (jump snapshot "src/paint.rs" "crate::Hall::new")))
      (is (= ["src/level.rs" 5] (jump snapshot "src/lib.rs" "Hall::new")))
      (is (= ["src/paint.rs" 1] (jump snapshot "src/lib.rs" "level::Level::repaint"))))))

(deftest lists-each-use
  (let [lines ["fn helper() {}" "mod tests {" "  fn helper() {}" "  fn f() { helper(); level.helper(); helper }" "}" "impl Level { fn draw(&self) { self.draw(); Level::draw(); } }"]
        places (fn [definition-name line]
                 (mapv (juxt :line :column)
                       (uses/places {:path "a.rs" :language :rust :text (string/join "\n" lines)} {:kind :file :language :rust}
                                    {:name definition-name :path "a.rs" :line line})))]
    (is (= [[1 4] [4 12] [4 38]] (places "tests::helper" 3)))
    (is (= [[6 36] [6 51]] (places "Level::draw" 5)))))
