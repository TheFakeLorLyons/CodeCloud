# Adding a language

Everything CodeCloud knows of a language is in its folder here. Two lists name the folders: `languages` in [catalog.cljc](catalog.cljc) and `adapters` in [../languages.cljc](../languages.cljc).

| File | Holds | Needed |
| --- | --- | --- |
| `look.cljc` | `look`: which files are the language's, how its code is colored, and what the view and VS Code need to know | Always |
| `read.cljc` | `adapter`: the reader that turns a file's text into facts, and what goes with it | To read a language in depth |
| `resolve.cljc` | `resolvers`: where its imports lead, and the project files that guide them | When it has imports |
| `link.cljc` | One step over all its files, once they are read | When files say more together than alone |
| `names.cljc` | `naming`: how it writes names | When it marks them, as `$ink`, or joins them its own way, as `Level::draw` |

A language that builds on another uses its folder, as C++ uses C's and TypeScript uses JavaScript's.

## Coloring it

1. Write `look.cljc`. `languages` in the catalog lists what a look may hold, and [lexicons.cljc](lexicons.cljc) has the parts to build a lexicon from.
2. Add its `look` to `languages` in the catalog. The first there to claim an extension has it.
3. Add its extensions to the menus in `package.json`. VS Code reads those before any code runs, and a test names the ones that are missing.

A small language needs no more than this. Its files read:

```text
# Where everyone starts.
use "halls.maze"

room lobby {
  if dark { light lamp }
  enter hall
}
```

```clojure
(ns codecloud.languages.maze.look
  "How Maze files are known and colored."
  (:require [codecloud.languages.lexicons :refer [double-quoted lexicon word-set]]))

(def ^:private maze-lexicon
  (lexicon
   {:spans [double-quoted]
    :patterns [[:comment #"^#.*"]]
    :words {:reserved (word-set "room use if enter light")
            :constants (word-set "dark")
            :defining #{"room"}
            :types #{}}}))

(def look
  {:id :maze :label "Maze" :tag "maze"
   :extensions #{"maze"}
   :line-comment "#"
   :lexicon maze-lexicon})
```

## Reading it in depth

1. Write `read.cljc`, ending in its `adapter`. `adapters` in `codecloud.languages` lists what an adapter may hold, and `contract` in `codecloud.model.facts` lists the facts a reader gives.
2. Add its `adapter` to `adapters`, and `:analyzed? true` to its look.
3. Give its look an `:accent`, its color on the Language layer. A test measures that it stands apart from the others.
4. Add an example under `test/example/language-adapters`. A minimal one is enough. The `language-adapters` job records what CodeCloud reads from it when run with `--update-goldens`, and a program that follows [the examples' description](../../../test/example/README.md) is run as well.

[structure.cljc](structure.cljc) holds what readers share. `read-structured` does most of the work, given a function that finds a file's imports and one that finds its definitions. This is Maze's reader:

```clojure
(ns codecloud.languages.maze.read
  "Reads Maze for its rooms and the files they use."
  (:require [codecloud.languages.maze.resolve :as resolve]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure]))

(def ^:private complection-rules
  {:decisions #{"if"}})

(defn- room-at [tokens depths index]
  (let [open (inc index)
        close (structure/matching-close tokens depths open)]
    {:name (:text (nth tokens index))
     :kind :function
     :line (:line (nth tokens index))
     :end-line (:line (nth tokens close))
     :measure {:start (inc open) :end close :nesting (structure/brace-nesting tokens depths open close)}}))

(defn- maze-structure [tokens text-lines {:keys [name-chains] :as measuring}]
  (let [depths (structure/bracket-depths tokens)
        names-room? (fn [index] (= :definition (:kind (nth tokens index))))
        rooms (mapv #(room-at tokens depths %) (filter names-room? (range (count tokens))))]
    {:definitions (mapv #(dissoc % :measure) rooms)
     :top-level-forms (structure/statement-forms tokens text-lines rooms (fn [start _end] start)
                                                 (structure/items tokens depths))
     :measured (structure/measured-entries complection-rules tokens measuring rooms)
     ;; Which of these the files it uses define is found out later.
     :facts {:identifier-counts (frequencies (map :name name-chains))}}))

(defn- imports [tokens]
  (for [[{:keys [text line]} address] (partition 2 1 (scanner/significant tokens))
        :when (= "use" text)]
    {:specifier (scanner/unquoted (:text address)) :kind :import :resolver :maze :line line
     :brings-all? true :binds []}))

(defn read-file [path text options]
  (structure/read-structured :maze path text options imports maze-structure))

(def adapter {:read read-file :resolvers resolve/resolvers})
```

An import names its resolver and the names it `:binds`, each `{:local :name}`, whose uses `read-structured` counts. One that brings in every name, as an `#include` does, has `:brings-all? true` instead, and its uses come from the file's `:identifier-counts`. Ctrl-click follows both.

```clojure
(ns codecloud.languages.maze.resolve
  "Where the files that Maze uses lead."
  (:require [codecloud.model.source :refer [directory-of first-present joined]]))

(def resolvers
  {:maze (fn [{:keys [paths]} path {:keys [specifier]}]
           (first-present paths [(joined (directory-of path) specifier)]))})
```

## The parts a language may need

**Resolvers.** Any language's imports may name any resolver, whatever adapter brings it, and an import whose resolver no adapter brings throws. `:known-file` and `:shared-names` are in `codecloud.model.resolution` for all. What a resolver needs from the whole cloud goes in the adapter's `:index`, worked out once, when an import first asks. Of each file it sees only the `outline` in `codecloud.model.resolution`, because imports are resolved again only when that changes.

**Project files.** The adapter's `:manifests` are the files that guide its imports and are never pages, such as a `package.json`, each with its reader.

**The link.** An adapter's `:link` takes its own files' facts, the manifests, and the cloud file's settings, and returns the facts it changes. R's gives each file the scopes it `:shares-in` and `:sees`, since a package's files use one another's names without an import. Rust's follows paths such as `crate::level::draw()` through the tree of modules, and Java's follows names such as `level.draw()` through packages, supertypes, and the types of fields. [links.cljc](links.cljc) has `following` for these two, for a language whose code leads to files by the names it writes, and `keeping` for any link that should keep what an edit leaves alone. C's puts each header beside its source. Clojure's tells apart the files that declare the same namespace, as those of a project and its copy, leads each requirement to the nearest, and reads the setting `:main-folder` for which of them has the namespace's name. A look's `:sourced-share-names?` shares the names of scripts that one script sources, without a link.

**Names.** [names.cljc](names.cljc) says what a language's `naming` holds. Counting uses, listing them, and jumping from one all read names there.

**What a file is for.** `read-structured` takes it from the comment at the top of a file. `:doc-rules` in its options are for a language that says it another way, as [page_docs.cljc](page_docs.cljc) describes.

**A syntax tree.** C and C++ are read through tree-sitter. A look's `:grammar` names a file in `grammars`, which the build copies, and the options a reader takes then hold `:parse-tree`.

Clojure's reader stands apart. `codecloud.model.parse` reads its forms, and the counts of uses know its namespaces by name.

## What keeps it fast

- The view loads the looks and never the readers, so a look requires no `read.cljc`, `resolve.cljc`, or `link.cljc`, which a test checks.
- A reader runs on threads of its own, once for each file. The link runs at every change, so a slow one should keep what an edit leaves alone, as those in `links.cljc` do.
- The threads' script is compiled with `:advanced`, which renames what it can. Hint what a reader calls on a JavaScript library with `^js`, or the name is lost.

## What the tests check

Tests hold the two lists together, give every language a lexicon, keep resolvers and project files from colliding, compare the menus with the catalog, and check each reader's facts against the contract. Run `clojure -M:test-jvm` as you work, then `clojure -M:build test`, since a regex can work on the JVM and stop the whole bundle in JavaScript, and last `npm run e2e -- --only 'language-adapters,goldens'`.
