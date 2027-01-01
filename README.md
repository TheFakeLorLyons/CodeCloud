# CodeCloud

CodeCloud is a VS Code extension that renders any codebase as pages of real code floating in an idyllic sky. Every source file becomes a page set in the editor's own font, the pages of each folder gather in clouds with lines joining each page to its dependencies.

Zooming out of a file opens the cloud on the same line, and zooming into a page opens its file in a standard VS Code window.

Cloud view lets you see your code in context, and even lets you edit the code from the sky view. Give it a try!

Forever free, forever open source, forever opposed to exploitation and oligarchy. Let no one control code.

![CodeCloud's own code as pages inside tinted folder clouds under a day sky](docs/cloud-twilight.png)

>                             **Built using LLMs in conjunction with my brain.**
>                       **Advance the transhuman agenda - surrender your brain, today!**
                                                      :)

## Getting started

0. CodeCloud is on the [VS Code Marketplace](https://marketplace.visualstudio.com/items?itemName=CodeCloud.codecloud), so you can install it straight from the Extensions view!! Each release on the [Releases page](https://github.com/TheFakeLorLyons/codecloud/releases) also carries the built `.vsix`, ready for **Extensions: Install from VSIX...**.
   - If you want to alter the source code and rebuild it on your own machine or whatever, **Building from source** below shows how. Either way, you can do the following things:

1. Install CodeCloud and open a folder of code.
2. Run **CodeCloud: Enter Cloud View** from the command palette, or click the cloud button in a source file's title bar.
3. Accept the offer to create `codecloud.cld`, the cloud file, in the nearest project folder.

## At a glance

| | |
| --- | --- |
| Version | 0.4.9, pre-alpha |
| Languages highlighted | 19, and in VS Code every language its extensions color |
| Languages read in depth* | 12 |
| Arrangements** | 8 |
| Color layers | 7 built in, plus any the cloud file defines |
| Environments | 8 built in, plus rooms described in settings |
| Source | 55,000 lines of Clojure and ClojureScript in 317 namespaces, 179 of them as `.cljc` files |
| Tests | 788 tests, 37,366 assertions |
| Download | 3.5 MB |
| Network use | None by default; analysis runs on the local machine, the agent hub and the server for HTML windows listen only on 127.0.0.1, a model you add for tours is reached only at its provider, and windows load only what you open in them |

> *Q: "What does 'in depth' mean?" \
> *A: In depth, above, refers to the fact that this program requires adapters for each language that you want to be able to edit in the cloud view. "Languages Highlighted" means it will interpret those files as source code, but it does not yet have the ability to edit the code from the cloud view. -Those programs are listed in [FEATURES.md](features/FEATURES.md#languages). \
> **Q: "What is an 'arrangement'?"
> **A: An 'arrangement', here, refers to a ranking/sorting of the files based on arbitrary heuristics that I have incorporated with this program (a list of the base arrangements is in [FEATURES.md](features/FEATURES.md)). This program is designed to be extensible so that if you have the question "Which of my namespaces is making the most database calls?" The code should be able to follow whatever heuristic you think is fitting (i.e., if it isn't included, you have to make it, but it shouldn't be too hard). The plan is to create more heuristics over time, as this is a major feature of this program.

| Codebase | Language | Files | Lines | Full analysis |
| --- | --- | --- | --- | --- |
| malli 0.20.3 | Clojure | 100 | 23,307 | 4.1 s |
| clj-kondo 2026.10.26 | Clojure | 490 | 55,573 | 4.8 s |
| Lua 5.5.1 | C | 103 | 52,880 | 6.2 s |
| LevelDB 1.23 | C++ | 134 | 29,405 | 5.6 s |

`node dist/cli.js summary` measured these times in a Linux container.

## Features

| | |
| --- | --- |
| [Features](features/FEATURES.md) | What CodeCloud does, the languages it reads, 3D models in the cloud, AI agents and models of your own, and the current limits |
| [Tours](features/TOURS.md) | Slideshows of the code on a whiteboard, written by you or an agent, on which you accept or reject changes and talk with the agent |
| [Controls](features/CONTROLS.md) | Every key, click, and command: moving around, editing and finding, the inspect key, windows and the grid, and the REPL |

## Settings

| Setting | Default | Meaning |
| --- | --- | --- |
| `codecloud.zoomOutThreshold` | 150 | How far, in percent, the editor zooms out before the cloud opens |
| `codecloud.useStandardZoomKeys` | true | Ctrl+- and Ctrl+= zoom covered files toward the cloud and back |
| `codecloud.sky` | simple | `simple`, `auto`, `day`, `twilight`, `night`, `clock`, `backrooms`, `night-library`, or the name of a space in `codecloud.spaces` |
| `codecloud.simpleColor` | | The color of the **Simple** backdrop overhead, such as `#1b2340`; empty follows the editor theme |
| `codecloud.spaces` | [] | Rooms or mazes of rooms for the cloud to float in |
| `codecloud.editorColors` | false | Draw code in the editor theme's colors |
| `codecloud.definitionPreview` | true | Preview a name's definition while Ctrl, or Cmd on macOS, is held over it; the Views pane switches it |
| `codecloud.toolbarColors` | colored | `colored` gives each icon at the top right a color of its own, `plain` draws them in the text color, and an object such as `{"all": "#ffffff"}` names colors by icon; the Views pane switches between the first two |
| `codecloud.pageCommands` | [] | Commands for the right-click menu of every page in every cloud, as the cloud file's `:commands` are for its own |
| `codecloud.blenderPath` | | Where Blender is, when CodeCloud doesn't find it by itself |
| `codecloud.historyLimit` | 60 | Most commits on the timeline |
| `codecloud.agents.enabled` | true | Run the agent hub |
| `codecloud.agents.address` | 127.0.0.1 | Where the agent hub listens; `0.0.0.0` reaches other computers |
| `codecloud.agents.port` | 0 | The agent hub's port; 0 keeps the workspace's own |
| `codecloud.agents.reporting` | full | How much agents report of their work: `full`, `agents`, `brief`, or `off` |
| `codecloud.agents.wavescopeBands` | fine | What wavescope's reads around a line give agents: `fine`, the exact lines alone, or `all`, with the medium and coarse bands and the peaks |
| `codecloud.agents.listenOnTours` | false | Agents that give a tour wait for what you pick and type on it, also set on a tour's first slide; off, only once you tell them to, in your own words or with **Ask it to listen** on a card |
| `codecloud.agents.showTests` | true | Agents are asked to keep the tests and experiments they write in the workspace, where the cloud shows them |
| `codecloud.agents.claudeCommand` | claude | The command that runs Claude Code, for registering the hub with it and starting it in a shell tab; a full path works when `claude` is not on the `PATH` VS Code started with |
| `codecloud.shell.fullScreenCommands` | claude, vim, nvim, and others | Programs that draw over the whole screen, which a tab joined to one of VS Code's terminals runs there, shown at once |
| `codecloud.assistant.cacheLifetime` | 5m | How long Anthropic keeps the conversation with a model for tours cached, `5m` or `1h` |

The color row at the foot of the sky button's list picks Simple's color, which `codecloud.simpleColor` keeps. Pages take their day look on a light color and their night look on a dark one, and **Default** returns Simple to the editor theme's colors.

A space in `codecloud.spaces` is one room around the cloud, or rooms in every direction with walls placed at random between them. Each surface takes a color and one of the patterns `plain`, `stripes`, `grid`, `tiles`, `checks`, `dots`, `carpet`, or `wallpaper`, `light` says whether pages take their day or night look, and whatever a space leaves out comes from a plain room with lamps in its ceiling. Spaces join the sky button's list as soon as the setting changes.

```json
"codecloud.spaces": [
  {
    "name": "Greenhouse",
    "layout": "room",
    "light": "day",
    "walls": { "color": "#dbe9d3", "pattern": "grid", "patternColor": "#9dbb94" },
    "floor": { "color": "#6d5a45", "pattern": "checks", "patternColor": "#5b4a39" },
    "ceiling": { "color": "#f1f7ef", "pattern": "grid" },
    "lamps": "#fffbe8",
    "folders": "discs"
  }
]
```

## The cloud file

`codecloud.cld` is an EDN map covering the folder that holds it, and every key is optional. `deps.edn` may carry the same map under `:codecloud/config`.

| Key | Meaning |
| --- | --- |
| `:include`, `:ignore` | `.gitignore` patterns narrowing the cloud |
| `:views` | Named parts of the cloud |
| `:languages`, `:extensions` | Languages or file types to read |
| `:flags`, `:complection` | What counts toward complection, and its thresholds |
| `:weights` | How much each measurement counts toward importance |
| `:color-layers` | Extra color layers, shading pages by a measurement or by how often a flag matches, or coloring the paths patterns match |
| `:include-paths` | More C and C++ include folders |
| `:main-folder` | The folder whose pages have their namespaces' names when files elsewhere, as in a copy, declare the same ones |
| `:models` | 3D models in the cloud: files, or maps with a `:file` and `:scale`, `:around?`, or `:run` |
| `:commands` | Commands for every page's right-click menu, each with a `:title`, a `:shell` line or a VS Code `:command`, and a `:window` to show |

The measurements are `:lines`, `:functions`, `:definitions`, `:references`, `:dependents`, `:dependencies`, `:external-dependencies`, `:complection`, and `:flags`, and a color layer may also shade by `:importance`.

```clojure
{:flags {:database [next.jdbc/execute! next.jdbc/execute-one!]}
 :weights {:dependents 0.5}
 :color-layers {:database-calls {:flag :database :colors ["gray" "purple"]}
                :long {:metric :lines :colors ["green" "red"]}
                :tests {:patterns ["test/"] :color "pink"}}}
```

## Status

| Version | Shipped |
| --- | --- |
| 0.1.0 | Pages, folder clouds, dependency lines, cloud files, the zoom portal, views, search, history |
| 0.2.0 | Arrangements, complection, gradient lines, spacing, movable pages, a living sky |
| 0.3.0 | Search results and complection thresholds in the cloud file |
| 0.3.1 | Non-Clojure files are counted as pages; Python, JavaScript, TypeScript, CSS, HTML, and shell read in depth |
| 0.3.2 | Color layers |
| 0.3.3 | The views panel, the color chooser, editing in the cloud, the twilight sky, tinted clouds |
| 0.4.0 | C and C++ through tree-sitter, editor theme colors, faster analysis |
| 0.4.1 | C and C++ headers as pages of their own, C++ modules, one line per dependency, go to definition, the REPL pane with results shown in place, and a caret that stays put |
| 0.4.2 | The agent hub and its tools, agents shown at work, the assistant, Calva-style editing, evaluation, and REPL sharing, the dock, Simple and the Backrooms, and color layers by flag |
| 0.4.3 | Windows of web pages, HTML, Markdown, PDFs, and images, the grid, commands for a page, toolbars that hide, Ctrl+Alt+R in the cloud, and the Ignored list |
| 0.4.4 | The inspect key with definitions previewed at the pointer and jumps walked back and forward, find and replace, tabs and a zoom for each grid cell, terminals in the REPL pane and the grid, agents followed as they connect, the test suite, file types as pages, Markdown and notebook windows rendered by VS Code, and every language VS Code knows read as pages with its grammars and language features |
| 0.4.5 | Windows whose pages answer the pointer at any display scale, the Views pane's files and folders on the trail of jumps, Ctrl+Alt+H for the whole cloud, and conversations that outlast their cloud's tab |
| 0.4.6 | Uncommitted changes as a color layer, boxes behind changed lines, and the committed text under Ctrl+Shift, a stricter host check on the agent hub, and JVM tests in seconds |
| 0.4.7 | R, Rust, and Java read in depth, Ctrl-click by a file's own imports in every language, clouds of hundreds of pages drawn faster, a history that plays, old code beside new, and a UI that flips to the left |
| 0.4.8 | Tours of the code on a whiteboard, given by people and by agents, a review of what has changed as a tour, 3D models in the cloud, commands in the cloud file, and a cloud that outlives a crash of the graphics |
| 0.4.9 | A page for each file where copies of a project declare the same namespaces, agents connected while they already run in a shell tab, agents on a tour that wake only for what you do, toolbar buttons that open to show their names, and controls and features in files of their own |

| TODOs | State |
| --- | --- |
| Kotlin, C#, Go, Ruby, PHP, Lua, Julia | Highlighted, with definitions, colors, hovers, and jumps from VS Code's language extensions; adapters for lines next |
| Languages CodeCloud does not list | In VS Code, pages colored by VS Code's grammars, with definitions, hovers, and jumps from its language extensions |
| Architecture view of components and interop seams | Planned |
| Role highlighting of state, logic, models, and views | Planned |
| Workbench, a full-screen editor with the cloud in a corner | Stretch goal |
| Drawing on the whiteboard | Planned |
| Godot scenes in the cloud, first as models and then running | Planned |
| The code a project depends on, such as `clojure.core`, as pages tinted apart from its own | Planned |

[FEATURES.md](features/FEATURES.md#current-limits) lists the current limits.

## Building from source

The build calls the ClojureScript compiler directly and bundles with esbuild. It needs a JDK, the Clojure CLI, and Node.js 18 or newer.

```shell
npm install
clojure -M:build release            # dist/extension.js, dist/analysis-worker.js, dist/webview.js, and dist/wavescope.mjs
clojure -M:build test               # tests on Node
npx vsce package                    # codecloud-0.4.9.vsix
clojure -M:build cli harness        # command-line analyzer and browser harness
node dist/cli.js summary path/to/project
node dist/cli.js bundle path/to/project --history 20   # then open dev/index.html?data=project
```

On Windows, antivirus scanners, sync clients such as Google Drive and OneDrive, and editors watching the folder can hold a file for a moment, which `npm install` and the build report as a busy resource, EBUSY, or EPERM. The build tries a held file again a few times and waits for `dist` to settle before `vsce` packs it, and a folder outside any synced drive avoids the holds altogether. `.vscodeignore` leaves out every hidden file and folder, such as the caches clj-kondo, clojure-lsp, and Calva write while the folder is open in VS Code, so a cache changing while `vsce` reads it no longer breaks the package.

| Namespace | Role |
| --- | --- |
| `codecloud.languages` | A folder per language, with its look and what reads it in depth, the catalog and the adapters that list them, and the one lexer and the helpers they share |
| `codecloud.model` | Reading, import resolution, the graph, and measurements, all portable `.cljc` |
| `codecloud.presentation` | The view model as pure functions, `ui-state` routing each event to the namespace of its feature |
| `codecloud.render` | three.js drawing, input, and panels, with a module for each kind of backdrop, the models, and the windows and the grid |
| `codecloud.agents` | The agent hub: MCP messages, the roster of agents, where they work, and the tools they get, the cloud's own among them as a registry of one namespace per tool |
| `codecloud.assistant` | A model of one's own that gives tours, apart from VS Code: providers, streamed replies, conversations, and runs through the hub's tools |
| `codecloud.io`, `codecloud.vscode` | Files, git, tree-sitter, nREPL and MCP connections, the server for HTML windows, and the VS Code host, its handlers for the view's messages grouped by feature and the VS Code API it uses split by area under `codecloud.vscode.api` |
| `runners` | What runs in other programs to make models, so far Blender |
| `codecloud.protocol`, `codecloud.packed` | Messages between view and host, and the lighter text they and the analysis threads' facts travel as |

## Testing

`npm run e2e` runs the unit tests, the goldens, the language adapters' examples, the browser harness drivers, drivers of a real VS Code, and jobs on a generated folder of 20,000 files, spread across the machine's cores. [test/README.md](test/README.md) describes the unit tests, [test/example/README.md](test/example/README.md) the examples, one program written in each language CodeCloud reads, and [test/e2e/README.md](test/e2e/README.md) the suite, its options, and a first run on Windows.

```shell
npm install
npm run e2e                     # every job
npm run e2e -- --only unit-*    # the unit tests alone
```

## Making your own

Settings and the cloud file cover the common cases without a build. A question such as which namespaces make the most database calls takes a flag naming those calls and a color layer shading by it, as in the cloud file example above. Each of the rest is an entry or two in the namespaces named here.

| To add | Change |
| --- | --- |
| A room or maze to float in | A space in the `codecloud.spaces` setting |
| A check that counts toward complection | A flag under `:flags` in the cloud file, which a color layer can then show apart |
| A color layer | An entry under `:color-layers` in the cloud file |
| A built-in environment | A map in `built-in` in `codecloud.presentation.environments`, naming its backdrop, light, and how folders gather |
| A kind of backdrop | A module under `codecloud.render` with a create function and an update function, named in `kinds` in `codecloud.render.backdrop` |
| A kind of window | Its size in `window-sizes` and its extensions in `kinds-by-extension` in `codecloud.presentation.windows-state`, a branch drawing it in `show-content!` in `codecloud.render.windows`, a branch in `load-file-window!` in `codecloud.vscode.session.window-messages` when it needs more than the file's address, and its extensions in the `when` clauses of the menus in `package.json`; pages of those files then offer **Open its preview** |
| A program that makes models | `:run` in the cloud file, or for everyone an entry in `makers` in `codecloud.model.makers`, as [the guide to makers](runners/README.md) shows |
| A measurement | A function of the graph node in `measurements` in `codecloud.model.metrics`, which `:weights` and `:color-layers` then accept |
| An arrangement ranking by a measurement | A map in `arrangements` in `codecloud.presentation.arrangement` with its label, measurement, and unit, and a `:tie-breaker` measurement where many pages would tie |
| A tool for agents | A namespace under `codecloud.agents.cloud-tools` defining `tool` as `{:spec :answer}`, with `:paths-to-read` naming the files its answer reads and `:touched` naming the places a call shows the agent at, added to `registry` there |
| A language highlighted only | A folder under `src/codecloud/languages` with a `look.cljc`, as [its guide](src/codecloud/languages/README.md) shows, and a line in `languages` in `codecloud.languages.catalog` |
| A file type | An entry in `file-types` in `codecloud.languages.catalog` |
| A command the cloud's menus offer first | An entry in `featured` in `codecloud.vscode.session.command-messages`, naming the command's id, or its extension and a pattern for its titles, and the places it shows, a language's pages or `:sky` |
| An event of the view, or a message from the host | A handler in `handlers` or `message-handlers` in its feature's namespace under `codecloud.presentation`, a new feature's maps joining `feature-handlers` or `feature-message-handlers` in `codecloud.presentation.ui-state` |
| Something VS Code does for the cloud | A function in `codecloud.vscode.capabilities`, named for its intent, resolving to nil where VS Code cannot help so the cloud falls back on its own way |
| A language read in depth | A `read.cljc` in the same folder, with what else [the guide](src/codecloud/languages/README.md) names, a line in `adapters` in `codecloud.languages`, and an example in `test/example/language-adapters`, which the `language-adapters` job runs and reads |
| Names found through imports, as Clojure's are | Requirements with `:alias` and `:refers` from the language's adapter, kept on its pages by `names-reached` in `codecloud.model.graph`, so far for Clojure's pages alone, and read by `codecloud.presentation.definitions`; a definition's `:end-line` gives its preview its end |
| What the inspect key lights in a language | A branch in `lights` in `codecloud.presentation.inspection` |

## Some more pretty pictures (demonstrating 'arrangements')!!

![Source code ranked by length](docs/ex/ranked-largest.png)
![Source code ranked by dependencies](docs/ex/ranked-dependencies.png)
![Source code ranked by complection](docs/ex/ranked-complected.png)
![Source code ranked by use](docs/ex/ranked-used.png)
