# Tests

The unit tests call CodeCloud's code directly, with no editor or browser. Every test runs on Node, and the portable `.cljc` tests run on the JVM as well.

| Folder | Covers |
| --- | --- |
| `codecloud/model` | Parsing, imports and their resolution, the graph, complection, the cloud file, ignoring |
| `codecloud/languages`, `languages_test.cljc` | The lexers, the language adapters, C and C++ included, the languages the catalog learns from VS Code, and how grammar scopes map to token kinds |
| `codecloud/presentation` | The view model: state handlers, layouts, editing, find, panes, windows, the REPL, asking the host |
| `codecloud/agents` | The agent hub, MCP, presence, launching agents, and the cloud's tools |
| `codecloud/assistant` | Providers, streamed replies, conversations |
| `codecloud/io` | nREPL, MCP over HTTP and stdio, tree-sitter, TextMate grammars, the file server and the pages it publishes, theme files |
| `codecloud/vscode` | Host logic that runs without VS Code, such as REPL tabs, Calva's API, reading VS Code's language features, and reading extensions' language declarations |
| `example` | One program written in each language CodeCloud reads, which the `language-adapters` job runs and reads: see [example/README.md](example/README.md) |
| `e2e` | The whole suite, with the browser harness and a real VS Code: see [e2e/README.md](e2e/README.md) |

The fixture projects in `test-resources` are `orchard` in Clojure, `polyglot` in twelve languages, `c-family`, editor `themes`, `windows` with Markdown, a PDF, and an HTML page, and `features` with two Kotlin files whose symbols, colors, hovers, and jumps come from the editor, two Python files whose adapter leaves some names to it, and a file in Nimbus, a language only the e2e provider extension declares. The harness reads `orchard`, `polyglot`, and `features` as bundles in `dev/data`, which `node dist/cli.js bundle` writes again after a fixture changes, `features` with `--languages test-resources/editor-languages.edn` so the bundle reads Nimbus as VS Code would.

```shell
clojure -M:build test            # every test on Node
clojure -M:test-jvm              # the .cljc tests on the JVM
npm run e2e -- --only unit-*     # both, through the suite's runner
```

A new `_test.cljc` file runs on the JVM as it is. On Node, it also needs a line in `codecloud/test_runner.cljs`.

The JVM runs namespaces side by side. One that changes state others read, as `languages/catalog_test.cljc` does, marks its `ns` form `^:serial` and runs alone. `clojure -M:test-jvm --serial` runs them all one at a time.
