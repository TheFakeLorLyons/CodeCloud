# The suite

`npm run e2e` runs every test CodeCloud has, as jobs spread across the machine's cores. A run builds what its jobs need, packages the extension from the working tree, and leaves its logs, a summary, and screenshots of failed checks in `out/e2e/<date-time>/`.

| Jobs | Run |
| --- | --- |
| `unit-node`, `unit-jvm` | The unit tests, described in [../README.md](../README.md) |
| `goldens` | The analyzer's summaries of the fixture projects, held against `goldens/` |
| `language-adapters` | The examples in [../example](../example/README.md), run through their own toolchains and in Chromium, and read by the analyzer, held against `goldens/noclip` and `goldens/language-adapters` |
| `many-files` | The analyzer on a generated folder of 20,000 files, outside git and as a repository, and the harness drawing the 6,000 source files it reads |
| `harness-*` | Twenty-two drivers of the browser harness, `dev/index.html`, where the cloud runs beside a stand-in host |
| `vscode-*` | Sixteen drivers of VSCodium, the MIT-licensed build of VS Code, with CodeCloud installed, `vscode-many-files` opening the generated folder and `vscode-models` building the lighthouse too where Blender is installed |

| Path | Holds |
| --- | --- |
| `run.cljs` | The entry point and its options |
| `codecloud/e2e/` | The runner, the job table in `jobs.cljs`, preparation, and helpers for checks, the harness, and VS Code |
| `drivers/` | One driver per area, each a script of checks |
| `fixtures/demo` | The small Clojure project the VS Code drivers open |
| `fixtures/models` | A small maker of models and a scene for it, and a script for Blender whose lines are easy to lose count of |
| `fixtures/agent` | A stand-in for Claude Code's command line, so no driver runs the real `claude` |
| `fixtures/provider` | An extension standing in for language and Markdown preview extensions, with Kotlin's features and Nimbus, a language of its own with a grammar, which `vscode-features` loads beside CodeCloud |
| `goldens/` | The analyzer's expected summaries of the fixtures and digests of the examples, and the runs every example prints alike |

## Running

```shell
npm install
npm run e2e                                  # every job
npm run e2e -- --help                        # every option
npm run e2e -- --list                        # the jobs and the seconds each takes here
npm run e2e -- --only vscode-repl --keep     # one job, keeping its folder
npm run e2e -- --skip 'vscode-*'             # every job but the VS Code drivers
npm run e2e -- --only goldens --update-goldens
CODECLOUD_E2E_MANY_FILES=100000 npm run e2e -- --only 'many-files,vscode-many-files'
npm run e2e -- --only language-adapters
```

The `language-adapters` job skips each example whose toolchain the machine lacks, such as Python 3.12, Bash 4.3, `cc`, a `c++` with C++20's `std::format`, or the Clojure CLI, and names what it needed in its log. It compiles the style sheets only when `sass` and `lessc` are on the path, as `npm install --global sass less` puts them.

The generated folder holds Clojure namespaces in one flat folder, Clojure, JavaScript, and Python files in folders of 100 under `src/`, and a tenth of its files under `node_modules/`, which CodeCloud always ignores. It lives in the system's temporary folder, outside any repository, until the job ends. A cloud of thousands of pages draws slowly in software while its layout settles, so these jobs give each click two minutes. In PowerShell, set the variable first with `$env:CODECLOUD_E2E_MANY_FILES = 100000`.

| Option | Effect |
| --- | --- |
| `--only a,b`, `--skip a,b` | Picks jobs by name; a name ending in `*` matches a prefix |
| `--lanes n` | Jobs at once; by default a quarter of the logical cores, at most four, or half of them with `--gpu`, within the memory at 1.5 GB a job |
| `--shard i/n` | The ith of n equal shares, for spreading a run over CI machines |
| `--gpu`, `--headed` | Draws with a GPU when Chromium finds one, and in software otherwise; shows the windows |
| `--vsix file`, `--vscode file` | Tests a package already made, or runs another VS Code |
| `--no-build`, `--keep` | Reuses the builds in `dev/` and `dist/`, and keeps each job's folder |
| `--update-goldens` | Writes the analyzer's present summaries and digests as the goldens |

The longest jobs start first, by the times the last run on that machine took. A job that fails runs again alone at the end, and a pass on that try is reported as FLAKY. A driver still running after ten minutes is stopped. Drawing in software, every Chromium spreads its frames over all the cores, so a machine with a GPU runs the suite faster with `--gpu`. Before the jobs start, `--gpu` asks Chromium which renderer it draws with, names the GPU it found, and on Linux tries the other graphics backends before falling back to software. Software drawing hides the faults of graphics cards and their drivers, such as the wrong page colors fixed in 0.4.8-4. The two faults known so far are watched for in software: in every `harness-*` job, `drawing_watch.js` looks at what the page sends to the card, and the job fails on a depth texture without a stencil or a shared buffer with room for one instance. The `harness-graphics-card` job finds the GPU by itself, draws the same views with it and in software, and compares them. For a look at everything else, run the `harness-*` jobs with `--gpu`. VSCodium and Playwright's Chromium download on the first run into caches the later runs reuse. On Linux, every VS Code draws on an Xvfb display of its own, so several run at once; on Windows and macOS their windows open on the desktop one at a time, since windows on one desktop share the keyboard's focus.

## A first run on Windows

The suite has run in full only on Linux so far. These steps take it through its Windows paths one at a time, so a failure points at one cause. PowerShell splits an unquoted comma into separate arguments, so lists of jobs stay in quotes.

1. Install a JDK, the Clojure CLI for PowerShell, Node.js 18 or newer, and git, then run `npm install`.
2. `npm run e2e -- --only 'unit-node,goldens'` runs the Clojure CLI through PowerShell and the drivers through nbb.
3. `npm run e2e -- --only harness-cloud` downloads Playwright's Chromium and drives it.
4. `npm run e2e -- --only vscode-basics --keep` downloads VSCodium into `%LOCALAPPDATA%\codecloud-e2e`, installs the package, and opens a window.
5. `npm run e2e -- --only 'vscode-shells,vscode-agents'` tries node-pty, a PowerShell terminal, and the stand-in `claude.cmd`.
6. `npm run e2e` runs everything; `npm run e2e -- --gpu` runs it again drawing with the GPU.

A click elsewhere while a VS Code driver types can fail its check, so leave those windows alone or skip them with `--skip 'vscode-*'`. When a step fails, its run folder holds `prepare.log`, the job's log, and `shots/`. Under WSL, the suite runs as it does on Linux, with xvfb, a JDK, the Clojure CLI, and Node installed inside WSL.

## On GitHub Actions

`.github/workflows/suite.yml` runs the suite when started from the Actions tab, in three shares on Linux runners, drawing in software. A share that fails keeps its run folder as an artifact.

## Adding a driver

A driver is a script under `drivers/` around `check/run!`, plus a row in `codecloud/e2e/jobs.cljs`.

```clojure
(ns harness-example
  "One area in the browser harness."
  (:require [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.harness :as harness]
            [promesa.core :as p]))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard"})
           _ (harness/dispatch! page [:toggle-pane :views])
           opened (harness/state-becomes! page [:open-panes :views] some?)]
     (check! "the Views pane opens" (true? opened)))))
```

```clojure
(harness-job "harness-example" "harness_example.cljs" 30)
```

A VS Code driver works the same way through `codecloud.e2e.vscode`, with `launch!`, `enter-cloud!`, `run-command!`, `answer-input!` for VS Code's input boxes, and `cloud-frame` for the webview. Text for the palette, quick open, and input boxes goes into their field directly, since keys typed at the window work the cloud's shortcuts whenever its webview takes the focus back. `launch!` takes `:extension-paths`, folders of further extensions to load beside CodeCloud, as `vscode-features` loads `fixtures/provider`. To ignore a failure, use `.catch`: on nbb, `p/catch` rethrows an error thrown inside `p/let` or `p/do` when its handler returns nil.

## Not covered

The real providers of a model for tours, Calva's REPL tab, page commands run by the host, and git history inside VS Code have unit or harness coverage only. So do hovers, definitions, and references from VS Code's language features, since a VS Code driver cannot point at a name on a page; `vscode-features` covers symbols, which travel the same way. A driver cannot see the colors a grammar draws on a page either, so `vscode-features` reads CodeCloud's log for the grammar coloring the Nimbus page, and `harness-asking` checks the tokens the view takes.
