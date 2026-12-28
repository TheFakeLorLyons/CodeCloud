(ns codecloud.languages.r-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.languages :as languages]
            [codecloud.languages.lexer :as lexer]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.facts :as facts]
            [codecloud.model.snapshot :as snapshot]
            [codecloud.presentation.definitions :as definitions]))

(defn- written
  "[kind text] of each token that isn't space."
  [& lines]
  (into []
        (comp cat (remove #(= :space (first %))))
        (lexer/tokenize-lines (catalog/lexicon-for :r) (vec lines))))

(deftest lexes-operators-whole
  (is (= [[:text "x"] [:text "<-"] [:text "-"] [:number "1"]] (written "x<--1")))
  (is (= [[:text "total"] [:text "<<-"] [:text "a"] [:text "%||%"] [:text "b"] [:text "%in%"] [:text "xs"]]
         (written "total <<- a %||% b %in% xs")))
  (is (= [[:number "5"] [:text "->"] [:text "x"]] (written "5->x")))
  (is (= [[:text "stats"] [:text "::"] [:text "sd"] [:bracket "("] [:text "x"] [:bracket ")"] [:text "|>"] [:text "print"]]
         (written "stats::sd(x) |> print"))))

(deftest lexes-names-that-hold-dots
  (is (= [[:definition "print.level"] [:text "<-"] [:special "function"] [:bracket "("] [:text "x"] [:text ","]
          [:text "..."] [:bracket ")"]]
         (written "print.level <- function(x, ...)")))
  (is (= [[:definition "twice"] [:text "<-"] [:text "\\"] [:bracket "("] [:text "n"] [:bracket ")"]] (written "twice <- \\(n)")))
  (is (= [[:text "`my name`"] [:text "<-"] [:text "été"]] (written "`my name` <- été")))
  (testing "and members named by words that are reserved elsewhere"
    (is (= [[:text "self"] [:text "$"] [:text "library"]] (written "self$library")))))

(deftest lexes-raw-strings
  (let [kinds (fn [& lines] (distinct (map first (apply written lines))))
        text (fn [& lines] (string/join (map second (apply written lines))))]
    (is (= [:string] (kinds "r\"(C:\\dir\\)\"")))
    (is (= [:string] (kinds "R'--[a ] b ]- c]--'")))
    (is (= [:string] (kinds "r\"{first }" "last}\"")) "across lines")
    (is (= "r\"(a \"quoted\" word)\"" (text "r\"(a \"quoted\" word)\"")) "a space inside belongs to the string")
    (is (= [[:text "bar"] [:string "\"(x)\""]] (written "bar\"(x)\"")) "a name that ends in r starts none")))

(defn- read-lines [& lines]
  (let [file-facts (languages/analyze-file "a.R" (string/join "\n" lines) {})]
    (is (nil? (:parse-error file-facts)))
    (is (empty? (facts/problems file-facts)))
    file-facts))

(defn- definitions-in [& lines]
  (mapv (juxt :name :kind :line :end-line) (:definitions (apply read-lines lines))))

(deftest finds-what-a-script-assigns
  (testing "functions and values, by every arrow"
    (is (= [["carve" :function 1 3] ["twice" :function 4 4] ["size" :value 5 5] ["low" :value 6 6] ["high" :value 6 6]
            ["seed" :value 7 8] ["%||%" :function 9 9] ["my name" :value 10 10] ["quoted" :value 11 11]]
           (definitions-in "carve <- function(width," "                  height) {" "  inner <- function() 1 }" "twice = \\(n) n * 2"
                           "size <- 5L; size[2] <- 3; names(size) <- \"a\"" "low <- high <- 3" "seed <-" "  clock()"
                           "`%||%` <- function(a, b) if (is.null(a)) b else a" "`my name` <- 1" "7 -> \"quoted\""))))
  (testing "a statement goes on while a bracket, an operator, or a header leaves it open"
    (is (= [["total" :value 1 3] ["pick" :function 4 6] ["mode" :value 7 8] ["last" :value 9 9]]
           (definitions-in "total <- xs |>" "  sum() +" "  1" "pick <- function(x)" "  if (x) 1" "  else 2" "mode <- c(1," "2)" "last <- 1"))))
  (testing "names an if gives, each once, and none that a loop or a call's = does"
    (is (= [["fast" :value 1 1]]
           (definitions-in "if (quick) fast = 1 else { fast <- 2 }" "for (at in 1:3) print(x = at)" "plot(width = 3)"))))
  (testing "a name in a block of its own stays there"
    (is (= [["kept" :value 3 3]]
           (definitions-in "test_that(\"it walks\", {" "  maze <- carve(1, 1) })" "suppressWarnings({ kept <- 1 })"
                           "local({ hidden <- 2 })" "tar_test(\"it runs\", { maze <- 3 })"))))
  (testing "a dot hides a name"
    (is (= [[".shelf" true] ["shelf" nil]]
           (mapv (juxt :name #(when (:private? %) true)) (:definitions (read-lines ".shelf <- list()" "shelf <- list()")))))))

(deftest finds-classes-and-their-members
  (testing "R6 and reference classes"
    (is (= [["Level" :type 1 6] ["Level$seed" :value 2 2] ["Level$draw" :function 3 4] ["Level$count" :value 5 5]]
           (definitions-in "Level <- R6::R6Class(\"Level\"," "  public = list(seed = NULL," "    draw = function(at = 1) {"
                           "      self$seed })," "  private = list(count = 0)" ")")))
    (is (= [["Dice" :type 1 1] ["Dice$state" :value 1 1] ["Dice$roll" :function 2 2]]
           (definitions-in "Dice <- setRefClass(\"Dice\", fields = list(state = \"numeric\"))"
                           "Dice$methods(roll = function() state <<- state + 1)"))))
  (testing "ggplot2's prototypes and S7 classes"
    (is (= [["GeomMaze" :type 1 3] ["GeomMaze$required_aes" :value 2 2] ["GeomMaze$draw_group" :function 3 3]]
           (definitions-in "GeomMaze <- ggplot2::ggproto(\"GeomMaze\", Geom," "  required_aes = c(\"x\", \"y\"),"
                           "  draw_group = function(self, data) data)")))
    (is (= [["Smiler" :type 1 2] ["Smiler$cell" :value 2 2]]
           (definitions-in "Smiler <- new_class(\"Smiler\", package = NULL," "  properties = list(cell = class_numeric))"))))
  (testing "S4 classes, generics, and methods, named as R names them"
    (is (= [["Maze" :type 1 1] ["area" :function 2 2] ["area,Maze" :function 3 3] ["+,Maze,Maze" :function 4 4]]
           (definitions-in "setClass(\"Maze\", representation(width = \"numeric\"))"
                           "setGeneric(\"area\", function(shape, ...) standardGeneric(\"area\"))"
                           "methods::setMethod(\"area\", \"Maze\", function(shape, ...) shape@width)"
                           "setMethod(\"+\", signature(\"Maze\", \"Maze\"), function(e1, e2) e1)")))))

(defn- uses-in [& lines]
  (select-keys (apply read-lines lines) [:local-references :identifier-counts]))

(deftest counts-the-names-a-script-uses
  (testing "its own definitions, and those it leaves to other files"
    (is (= {:local-references {"walk" 3} :identifier-counts {"carve" 2 "size" 1}}
           (uses-in "walk <- function(n) carve(n)" "walk(size)" "lapply <- walk; carve |> walk"))
        "a name the file assigns is its own")))

(deftest locals-are-no-uses
  (testing "a function's parameters and what it assigns"
    (is (= {:local-references {} :identifier-counts {"rng" 1}}
           (uses-in "f <- function(level, depth = level) {" "  maze <- level + rng" "  for (cell in maze) print <- cell" "  maze }"))))
  (testing "reach functions within, and not past their own"
    (is (= {"maze" 1 "go" 2}
           (:identifier-counts (uses-in "f <- function(maze) go(function() maze)" "g <- function() go(maze)")))))
  (testing "a value hides no function that is called, as in R"
    (is (= {"level" 2} (:identifier-counts (uses-in "f <- function() { level <- level(1); level(2); level }")))))
  (testing "a name means what is outside until it has its value"
    (is (= {"rng" 1 "%||%" 1 "dice" 1} (:identifier-counts (uses-in "f <- function() { rng <- rng %||% dice(); rng }")))))
  (testing "a value that a call gives may be a function"
    (is (= {"NS" 1} (:identifier-counts (uses-in "f <- function(id) { ns <- NS(id); ns(\"plot\") }")))))
  (testing "argument names, members, and the packages of qualified names name nothing here"
    (is (= {"plot" 1 "data" 2} (:identifier-counts (uses-in "plot(data$width, height = 2)" "data@slot <- NULL"  "stats::sd"))))))

(defn- imports-in
  "[[specifier line]]."
  [& lines]
  (mapv (juxt :specifier :line) (:imports (apply read-lines lines))))

(deftest finds-what-a-script-loads
  (testing "scripts, by the ways a path is written"
    (is (= [["R/maze.R" 1] ["R/rng.R" 2] ["here" 2] ["R/level.R" 3] ["utils.R" 4] ["lib/a.R" 5]]
           (imports-in "source(\"R/maze.R\", local = TRUE)" "source(here::here(\"R\", \"rng.R\"))"
                       "source(file.path(root, \"R\", \"level.R\"))" "source(paste0(root, \"/utils.R\"))"
                       "sys.source(envir = env, file = \"lib/a.R\")" "source(chosen)" "input$source(\"no.R\")"))))
  (testing "a folder of them, listed and then sourced"
    (is (= [["R" 1]] (imports-in "files <- list.files(\"R\", full.names = TRUE)" "for (file in files) source(file)")))
    (is (= [["R" 1]] (imports-in "invisible(lapply(dir(\"R\", pattern = \"[.]R$\"), source))")))
    (is (= [] (imports-in "list.files(\"data\")")) "but not one that is only listed")
    (is (= [["targets" 1] ["R" 1] ["steps" 2] ["R/maze.R" 3]] (imports-in "targets::tar_source()" "tar_source(\"steps\")" "tar_source(files = \"R/maze.R\")" "tar_source(chosen)"))
        "or by a pipeline of the targets package"))
  (testing "packages attached, loaded, or named with ::"
    (is (= [["stats" 1] ["dplyr" 2] ["pacman" 3] ["shiny" 3] ["DT" 3] ["jsonlite" 4] ["utils" 6]]
           (imports-in "library(stats)" "suppressPackageStartupMessages(require(\"dplyr\"))" "pacman::p_load(shiny, DT)"
                       "if (!requireNamespace(\"jsonlite\")) stop()" "library(chosen, character.only = TRUE)"
                       "utils::head(x); utils:::tail(x)" "# library(no)" "\"library(no)\""))
        "in the order they are written")))

(defn- built
  "Of {path lines}, manifests included."
  [files]
  (snapshot/build-snapshot (for [[path lines] files] (languages/analyze-file path (string/join "\n" lines) {})) {}))

(defn- edges-in [snapshot]
  (into #{} (map (juxt :from :to :kind)) (:edges snapshot)))

(defn- used-in
  "{definition uses} from other pages."
  [snapshot id]
  (into {} (map (juxt :name :inbound-count)) (get-in snapshot [:namespaces id :definitions])))

(defn- jump
  "Where `written` leads by the page's imports alone."
  [snapshot id written]
  (let [found (definitions/exact-choices snapshot id written 3)]
    (when (= 1 (count found)) ((juxt :path :line) (first found)))))

(deftest a-script-uses-what-it-sources
  (let [snapshot (built {"analysis/run.R" ["source(\"R/maze.R\")" "carve(3)"]
                         "R/maze.R" ["source(\"R/rng.R\")" "carve <- function(n) roll(n)"]
                         "R/rng.R" ["roll <- function(n) n"]
                         "other/maze.R" ["carve <- 1"]})]
    (is (= #{["analysis/run.R" "R/maze.R" :source] ["R/maze.R" "R/rng.R" :source]} (edges-in snapshot))
        "from the folder R runs in, which is one above the script's")
    (is (= {"carve" 1} (used-in snapshot "R/maze.R")))
    (is (= ["R/maze.R" 2] (jump snapshot "analysis/run.R" "carve")))
    (is (= ["R/rng.R" 1] (jump snapshot "analysis/run.R" "roll")) "through what that one sources")
    (is (empty? (get-in snapshot [:namespaces "analysis/run.R" :external-requires])))))

(deftest scripts-sourced-together-share-their-names
  (let [snapshot (built {"main.R" ["for (file in list.files(\"R\")) source(file)" "carve(depth)"]
                         "R/maze.R" ["carve <- function(n) roll(n, depth)"]
                         "R/rng.R" ["roll <- function(n, depth) n" "depth <- 2"]
                         "alone.R" ["roll(1)"]})]
    (is (= #{["main.R" "R/maze.R" :source] ["main.R" "R/rng.R" :source] ["R/maze.R" "R/rng.R" :shared]} (edges-in snapshot)))
    (is (= {"roll" 1 "depth" 2} (used-in snapshot "R/rng.R")))
    (is (= ["R/rng.R" 1] (jump snapshot "R/maze.R" "roll")))
    (is (nil? (jump snapshot "alone.R" "roll"))))
  (let [snapshot (built {"_targets.R" ["library(targets)" "tar_source()" "list(tar_target(level, carve(3)))"]
                         "R/maze.R" ["carve <- function(n) roll(n)"]
                         "R/rng.R" ["roll <- function(n) n"]})]
    (is (= {"carve" 1} (used-in snapshot "R/maze.R")) "in a pipeline too")
    (is (= ["R/maze.R" 1] (jump snapshot "_targets.R" "carve")))))

(deftest a-package's-files-see-one-another
  (let [snapshot (built {"DESCRIPTION" ["Package: mazes" "Version: 0.1"]
                         "R/maze.R" ["#' @importFrom stats runif sd" "carve <- function(n) roll(n) + runif(1)" "sd <- 1"]
                         "R/rng.R" ["roll <- function(n) rlang::abort(n)" "runif <- function() 1"]
                         "tests/testthat.R" ["library(testthat)" "library(mazes)" "test_check(\"mazes\")"]
                         "tests/testthat/helper-levels.R" ["small <- function() carve(2)"]
                         "tests/testthat/test-maze.R" ["test_that(\"it carves\", { maze <- small(); carve(maze) })"]
                         "scripts/try.R" ["mazes::carve(1); mazes:::roll(2)"]
                         "scripts/other.R" ["carve(1)"]})]
    (is (= #{["R/maze.R" "R/rng.R" :shared]
             ["tests/testthat/helper-levels.R" "R/maze.R" :shared]
             ["tests/testthat/test-maze.R" "R/maze.R" :shared]
             ["tests/testthat/test-maze.R" "tests/testthat/helper-levels.R" :shared]
             ["scripts/try.R" "R/maze.R" :import] ["scripts/try.R" "R/rng.R" :import]}
           (edges-in snapshot))
        "and a script beside the package does not without loading it")
    (is (= {"carve" 3 "sd" 0} (used-in snapshot "R/maze.R")))
    (is (= {"roll" 2 "runif" 0} (used-in snapshot "R/rng.R")) "a name taken from a package is that package's")
    (is (= ["R/rng.R" 1] (jump snapshot "R/maze.R" "roll")))
    (is (= ["R/maze.R" 2] (jump snapshot "scripts/try.R" "mazes::carve")))
    (is (= [] (definitions/choices snapshot "R/rng.R" "rlang::abort" 3)))
    (testing "packages from elsewhere are listed, and the cloud's own are not"
      (is (= ["testthat"] (get-in snapshot [:namespaces "tests/testthat.R" :external-requires])))
      (is (= ["rlang"] (get-in snapshot [:namespaces "R/rng.R" :external-requires]))))))

(deftest a-name-written-with-its-package-hides-no-bare-one
  (let [snapshot (built {"alpha/DESCRIPTION" ["Package: alpha"]
                         "alpha/R/roll.R" ["roll <- function() 1"]
                         "alpha/R/play.R" ["play <- function() alpha::roll() + roll()"]
                         "beta/DESCRIPTION" ["Package: beta"]
                         "beta/R/roll.R" ["roll <- function() 2"]
                         "beta/R/play.R" ["alpha::roll() + roll()"]})]
    (is (= {"roll" 3} (used-in snapshot "alpha/R/roll.R")))
    (is (= {"roll" 1} (used-in snapshot "beta/R/roll.R")))
    (is (contains? (edges-in snapshot) ["beta/R/play.R" "beta/R/roll.R" :shared]))
    (is (= ["beta/R/roll.R" 1] (jump snapshot "beta/R/play.R" "roll")))
    (is (= ["alpha/R/roll.R" 1] (jump snapshot "beta/R/play.R" "alpha::roll")))))

(deftest a-shiny-app-sees-its-folder-of-scripts
  (let [snapshot (built {"apps/maze/app.R" ["library(shiny)" "shinyApp(mazeUI(\"a\"), server)"]
                         "apps/maze/global.R" ["depth <- 2"]
                         "apps/maze/R/module.R" ["mazeUI <- function(id) depth"]
                         "apps/other/R/module.R" ["mazeUI <- 1"]})]
    (is (= #{["apps/maze/app.R" "apps/maze/R/module.R" :shared] ["apps/maze/R/module.R" "apps/maze/global.R" :shared]}
           (edges-in snapshot)))))

(deftest members-are-reached-through-their-owner
  (let [snapshot (built {"a.R" ["Dice <- setRefClass(\"Dice\", methods = list(roll = function() 1))" "roll <- function() 2"
                                "dice <- Dice$new(); dice$roll()"]})
        lines (fn [written] (mapv :line (definitions/choices snapshot "a.R" written 5)))]
    (is (= [1] (lines "Dice$roll")))
    (is (= [1] (lines "dice$roll")) "by the member's name when the owner is a value")
    (is (= [2] (lines "roll")) "and a bare name means no member")))
