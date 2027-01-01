# Features

What CodeCloud does, and where it stops. [README.md](../README.md) tells what CodeCloud is, [TOURS.md](TOURS.md) tells of tours, and [CONTROLS.md](CONTROLS.md) has every key, click, and command.

| Feature | Description |
| --- | --- |
| Pages of real code | Each file drawn at the editor's font and size, a line wider than a page's 100 columns wrapping onto the rows below it, and a minimap from afar |
| Folder clouds | A folder's pages gathered in a cloud tinted with its color |
| Dependency lines | One from each page to each page it requires, imports, includes, loads, or runs, or whose names it uses by a path, as Rust does, or as a file of the same R or Java package, shaded from one end's color to the other's, heavier across languages, and dashed into headers |
| Cycles and errors | Pulsing red for Clojure dependency cycles, amber for import loops a language allows, bright red for files that fail to parse |
| Arrangements | Folders, Relations, and ranked walls by **length, functions, uses, dependencies, complection, or uncommitted changes*** |
| Headers | C and C++ headers and module interfaces beside their source files in the same folder, on their own, or folded into those files |
| Go to definition | Ctrl-click, or Cmd-click on macOS, a name in readable code to fly to its definition, found through the file's own imports, then VS Code's language extensions, then by name, with a menu when several match, then back and forward along the jumps as a browser walks its history. From an earlier commit it flies to the definition as it is now, and a step back returns to the commit |
| The inspect key | Ctrl, or Cmd on macOS, held over readable code lights a name the cloud defines gold and previews its whole definition at the pointer, which the wheel scrolls through its file in the cloud, a bracket with its partner, a keyword with the form it names, and a literal with the collection holding it |
| Color layers | Language, Folder, Dependents, Importance, Complection, and Length, blended on each page, plus custom layers and colors |
| Uncommitted changes | The **Changes** layer shades each page on its own by how many lines differ from the last commit, charcoal gray for none and bright green for the most. While it is on, changed code stands on colored boxes, green behind added lines, yellow behind changed ones with the changed characters deeper, and a thin red seam where lines were removed. Holding Ctrl+Shift over a changed page with Changes on shows it as last committed, and Ctrl+Shift+D keeps the last commit beside it, column by column. The **Most changes** arrangement ranks pages by how many changes they hold, each edited spot counting once, and those with equally many by the lines they take |
| Complection | A score for each definition from its length, branches, nesting, asynchronous work, state changes, and flagged names |
| Editing in the cloud | A click on readable code places a caret that stays while you click around the cloud, and each change reaches VS Code's document unsaved; brackets come in pairs, Clojure indents as Calva and cljfmt indent it, and the bracket at the caret shows its partner |
| Find and replace | Ctrl+F opens a find bar over the file being edited, each match boxed in green on its page, with switches for case, whole words as the file's language reads them, and regular expressions; Ctrl+H adds the replace row, replacing one match at a time or every match as one change undo takes back |
| Problems | Errors and warnings from clj-kondo, through Calva or clojure-lsp, and from any other linter VS Code runs, underlined on the pages and listed under the pointer |
| New files | Made from the toolbar or a right-click, in the folder you are working in, a Clojure file starting with its `ns` form and opening for editing |
| REPL and terminals | Tabs of REPLs, of Calva's own REPL, and of terminals over the sky or in the grid, the REPLs in the namespace of the page clicked last, with evaluation on Calva's keys from the page being edited or from VS Code's editor, each result shown after the code it came from, and the terminals drawing Claude Code and other full-screen programs in their own colors |
| AI agents | An MCP hub inside VS Code that Claude Code, opencode, Codex, VS Code's own agents, and any other MCP client connect to, serving the cloud's own tools for the codebase's shape, its pages, uses, and your focus, and wavescope's views of code at several resolutions |
| Agents at work | Each agent's badge beside the line it works at, bands over what it read, a glow on what it changed, and pins it leaves for you, on pages in the cloud and in the grid alike, with the Coworkers pane showing whether each agent is ready, at work, or reconnecting and what its subagents do, and Follow, which takes up an agent the moment it connects, as soon as `claude` or another agent starts in a terminal |
| A model of your own | A model from Anthropic or any service speaking OpenAI's chat completions API, on this computer or elsewhere, gives tours and answers on their cards, reading through the agent hub's tools |
| Zoom portal | Ctrl+- from a file into the cloud at the same line, and a scroll into a page opens its file |
| Editor theme colors | The theme's syntax colors, font styles, and bracket pair colors, fitted to either sky |
| History | Recent commits, stepped through or played, with pages moving as the code changes, and any page of a commit put beside itself now, in the cloud or the grid |
| Views and filters | Named views, toggles for each language, folder, and page, each file and folder reached in the cloud by Ctrl+click or its right-click menu, **Save view**, switches under **HUD appearance** for names only, for hiding the dependency lines, for flipping the UI to the left, for hiding the totals and hidden folders under the cloud's name, for the toolbar's colors, for hiding the toolbars until the pointer reaches them, and for hiding the inspector, the preview of definitions under **Code peeking**, the open windows, each shown in the cloud or hidden there, and what the cloud leaves out, any of it brought in gray, each section but the folders closing from its heading |
| Finding and reading | Search, a names-only mode, an inspector that minimizes to its header or hides entirely, totals by language, a legend, and context menus |
| Windows | Web pages, HTML files with their scripts and styles, Markdown and notebooks as VS Code renders them, with the scripts extensions add to Markdown previews, PDFs, and images floating in the cloud beside the code, each kept current as its file or page changes, and a local server's page waiting while the server starts |
| Models | 3D scenes standing in the cloud with the code that builds them, a glTF file as it is or a script by Blender or another program, built again at each save. A click on a part marks the lines that made it, and the pointer on a line lights up what it made |
| The editor's language features | Pages in a language CodeCloud reads without an adapter, such as Kotlin or Go, take their definitions and colors from the language extensions VS Code runs. In every language, those extensions answer the jumps a file's imports leave open, say what a name is, and list the places that use it on Ctrl+Shift-click |
| Every language VS Code knows | In VS Code, files in a language CodeCloud does not list, such as Zig, Elixir, or Haskell, read as pages of that language whenever VS Code or an extension declares it, colored by VS Code's own grammar for it |
| VS Code's tabs | The files VS Code's tabs show, listed in the windows menu, a click flying to a text file's page or opening an image, PDF, or notebook in a window |
| Page commands | Any command VS Code's extensions offer, Calva's and Calva Power Tools' among them, the ones that matter most for the page's language listed first, run for a page's file from its right-click menu or with Ctrl+Alt+R as from the file's editor, command lines run in a terminal, and a window shown for what they serve |
| The grid | Up to four cells pinned to the screen side by side, as VS Code splits its editors, each holding pages, windows, REPLs, and terminals as tabs and zoomed on its own, rearranged by their headers and tabs and resized by the borders between them, each column's rows on their own, the pages open for editing |
| Tours | Slideshows of the code on a whiteboard, written by a person or an agent as one file, each slide with parts of files, or a view of the cloud itself, on the left and a card about them on the right. A slide can propose a change for you to accept, modify, or reject, and its code can be typed in. What you or an agent changed since the last commit can be reviewed as a tour. You can talk on the cards with the agent that gives the tour, ask one for a tour of any code, and let it make its changes. A new tour invites you to follow it |
| Side panes | Views, Arrange, Coworkers, Tours, and the inspector open together in a dock on the right, or on the left with the UI flipped, each minimizing to its header, with the borders between them and the dock's edge dragged to resize |
| Layout by hand | Pages moved anywhere while the cloud is open, and spacing opened or closed, remembered for each cloud, with **Reset to default** putting both back |
| Large codebases | A still cloud draws only as often as its cost allows, each analysis sends the view only the pages that changed, edits inside files leave the layout where it stands, and a page asks for its text only to draw from it, so a terminal stays quick beside a cloud of thousands of files |
| Environments | **Simple**, the first look, light enough for large codebases and modest computers, in the editor theme's colors or one you choose; skies by day, at twilight, by night, by the clock, or by the editor theme, with birds and airplanes and a still sky for reduced motion; the **Backrooms**; the **Night Library**; and rooms or mazes described in settings, all listed when the pointer rests on the sky button |

> *-Note that the above arrangements are the currently included arrangements of files.

![Up close at night, one namespace's code is readable while its neighbors recede](../docs/cloud-night.png)

## Languages

| Language | One page per | Lines come from | Definitions |
| --- | --- | --- | --- |
| Clojure, ClojureScript, Babashka | Namespace | Requires, string requires of JavaScript, Java imports, and scripts run by `shell`, `sh`, or `process` | Every `def` form |
| Python | Module | `import` and `from`, relative imports included | Functions, classes, methods, constants |
| JavaScript, TypeScript | File | `import`, `export from`, `require`, `import()`, and `tsconfig.json` aliases | Functions, classes, methods, constants |
| CSS, SCSS, Sass, Less | Style sheet | `@import`, `@use`, `@forward` | Classes, ids, custom properties, and `@keyframes`, and the variables, mixins, functions, and placeholders of Sass and Less |
| HTML | Page | Scripts, style sheets, modules, and local links | Ids, and what the scripts and styles inside it define |
| Shell | Script | `source`, `.`, and scripts run by path or interpreter | Functions, and variables set outside them |
| R | Script | `source`, `tar_source`, and folders of scripts sourced together, `library` and `pkg::name` of a package in the cloud, and the names a package's files, its tests, and a Shiny app's `R` folder share | Functions, values, operators, S4 generics and methods, and S4, R6, S7, ggproto, and reference classes with their members |
| Rust | File | `mod` and `use`, and paths in the code itself, such as `crate::level::draw()`, followed through `pub use`, `*`, and the crates of a workspace as `Cargo.toml` names them | Functions, methods, traits and other types, constants, statics, macros, and tests, those of modules written in the file included |
| Java | File | `import`, `import static`, and the types that the files of a package, a superclass, or the class around a name share without one, followed on through what a field holds and a method returns, as in `level.maze().size()` | Classes, interfaces, enums, records, annotations, methods, constructors, fields, constants, record components, and tests, nested ones by the types around them, as `Level.Builder.build` |
| C, C++ | File, a header beside its source | `#include`, through the include folders that `compile_commands.json`, CMake, Make, Meson, and `:include-paths` name, and C++ module imports; uses through a header count toward the source | Functions, methods, operators, types, macros, constants, and tests, read with tree-sitter |

Kotlin, C#, Go, Ruby, PHP, Lua, and Julia show as highlighted pages without lines, and the Language layer marks them unclassified. In VS Code, a language extension installed for one of them gives its pages more, as **The editor's language features** describes.

A Clojure namespace has one page, also when a `.clj` and a `.cljs` make it up. When files in different places declare the same one, as in a project and its copy or in notes that begin with an `ns` form, each has a page of its own. One has the namespace's name, and the others go by their paths. It is the one where Clojure would look for the namespace, or of several such the one in the cloud file's `:main-folder`, then one in a folder such as `src`, then the one the fewest folders down. A file that git ignores has the name only when no other file declares the namespace. A require, and a click on a name, lead to the nearest.

In VS Code, a file in any other language reads as a page of it whenever VS Code or an installed extension declares the language, by its extension, its file name, or the workspace's `files.associations`. The page goes by VS Code's name for the language in the legend, the Views pane, and the inspector, the Language layer marks it unclassified, and VS Code's own grammar for the language colors it, through the libraries VS Code colors with. Plain text, logs, and lists of ignored paths stay among the files the cloud leaves out, as do files no extension claims. The command line reads such languages from an EDN list given with `--languages`.

Markdown, EDN, JSON, YAML, TOML, CSV, XML, SVG, Mermaid, and text files join the cloud as pages of their text, without lines, and edit there as code does. The Views pane lists them under **File types**, apart from the languages, and each box hides its type's pages as a language's box does. Lock files that package managers write, such as `package-lock.json`, stay out.

## The editor's language features

CodeCloud reads Clojure, Python, JavaScript, and the other languages above with adapters of its own, and asks VS Code, and so the language extensions installed there, for what they leave open.

| Feature | From VS Code | On pages |
| --- | --- | --- |
| Go to definition | Ctrl-click flies to where the language server says the name is defined, or opens a place outside the cloud, such as a library's source, in VS Code's editor | In every language |
| Hover | The inspect key over a local, a library's name, or any other name without a definition in the cloud shows what the editor's hover says of it, rebuilt from harmless elements | In every language |
| Uses | Ctrl+Shift-click, Cmd+Shift-click on macOS, offers a menu of the places in the cloud that use the name | In every language |
| Definitions | The file's symbols become its page's definitions, so the inspector lists them and the inspect key previews them as any page's | Without an adapter, such as Kotlin or Go |
| Colors | The file's semantic tokens recolor its types, functions, and the names they declare | Without an adapter |

A jump on a page an adapter reads looks in three places, and the inspect key's preview in the same three:

1. The page itself and its imports, which answer at once, following a page that only passes a name on, as a Python package's `__init__.py` or a `pub use` in Rust does. An `#include`, a `source` in shell or R, and a star import bring in every name of the file they reach, and the files of an R or Java package see one another's names.
2. VS Code, when an extension there answers within half a second.
3. The definitions of the same name, on the page and the pages it uses. When only other pages of the cloud define it, a menu offers them. In Clojure this step is left out, since a namespace says where each name comes from.

A page without an adapter starts at the second step. Pages of an earlier commit skip it, since VS Code knows the files only as they are now.

A language server that starts with VS Code may read files late, so the cloud asks about a file's symbols and colors again for half a minute while nothing answers. Without such an extension, Ctrl-click goes by imports and names alone, and Ctrl+Shift-click goes to the definition, or says it has no list on a page without an adapter.

## Models

A model stands in the cloud, before the pages and in front of whatever sky there is. The cloud file names them:

```clojure
{:models ["scene.py"
          {:file "made/hills.glb" :scale 20 :around? true}]}
```

A `.glb` or `.gltf` file shows as it is. A Python script runs in [Blender](https://www.blender.org), which stays open without a window, so a scene the size of the lighthouse below changes about a second after you save its code, or a picture, a linked `.blend` file, or data that Python opened for it. VS Code asks once before it runs, and its status bar tells when a build is under way. `:run` names another program to build a script with, and [the guide to makers](../runners/README.md) says what it has to do.

[The lighthouse](../examples/lighthouse-scene/blender/README.md) comes with CodeCloud as an example to start from: five short files, a sea that moves, and a beam that turns. **CodeCloud: Open the Lighthouse Example** puts a copy in a folder you choose and opens its cloud.

A meter is as tall as ten lines of code, and taller where a large cloud would dwarf the model. `:scale` sets how many lines it is. A model stands in the middle, with the pages above and behind it. One with `:around? true` has the cloud in its own middle instead, for landscapes and rooms of your own.

A mistake in the script leaves the last model standing, says what went wrong, and marks the line in VS Code.

## AI agents

CodeCloud runs an MCP server, the agent hub, inside VS Code, so AI agents can learn the codebase's shape and read code by its structure before reading its lines. The hub listens on 127.0.0.1 and accepts only requests carrying its token, which VS Code's secret storage keeps outside the repository. It serves fourteen tools of the cloud's own, answered from CodeCloud's analysis and from what you are looking at, and seven from yogthos's [wavescope-mcp](https://github.com/yogthos/wavescope-mcp), which ships inside CodeCloud and reads code at several resolutions.

**CodeCloud: Connect an Agent**, the radio tower in the status bar, and the Coworkers pane behind the toolbar's agents button each offer the ways to connect.

| Agent | How it connects |
| --- | --- |
| Claude Code, in a terminal or its VS Code extension | Registers the hub with `claude mcp add` at Claude Code's local scope for the workspace, in the background, or copies the command; **Claude Code here** starts Claude Code in a shell tab of the cloud, given the hub, with no registration needed |
| opencode | Copies an `mcp` entry for `~/.config/opencode/opencode.json` |
| Codex | Copies an `[mcp_servers.codecloud]` table for `~/.codex/config.toml` |
| VS Code's agents, such as Copilot in agent mode | Find the hub by themselves, from VS Code 1.101 on |
| Any other MCP client | Copies the URL, the token, or a JSON configuration in the common `mcpServers` form |

**An agent that is already running.** One that runs in a shell tab of the cloud without the hub shows in the Coworkers pane under **Not connected**, and on a tour's card. **Connect it** there registers the hub with Claude Code and puts `/reload-plugins` in its prompt. Press Enter, and it connects in the middle of your conversation. For Claude Code in another terminal, choose **Claude Code** in the menu, then type `/reload-plugins` in it. If that doesn't connect it, leave it with `/exit` and go on with `claude --continue`. Other agents take the hub from their settings, and may have to be started again. **Any agent that is running** copies what to tell one so that it gives tours by their files, which takes no connection.

| The cloud's tool | Returns |
| --- | --- |
| `cloud_overview` | The folders, the most important pages with their lines, functions, dependents, importance, and complection, the dependency cycles, and the files that do not parse |
| `page_details` | One page's definitions with their lines and uses, what it requires and what requires it, and its most tangled forms |
| `uses_of` | Every file and line using a definition, with the code there, read through aliases and refers in Clojure and by name elsewhere |
| `path_between` | The shortest chain of requires between two pages, either way round, or what they both depend on |
| `cloud_view` | The pages your filter and named views show, by folder |
| `viewer_focus` | Where your caret and selection are, in the cloud or a VS Code editor, with the code there, the page lifted, and the pages on screen |
| `announce_work` | Shows you which file the agent works on and what it intends, under a subagent's own name when one passes it |
| `point_out` | Pins a note to a line for you, which flies there when clicked |
| `coworkers` | Every agent working here, with the file it is on, what it read and changed last, and what it intends |
| `tour_guide` | How to write and give a tour, and the tours the folder has |
| `tour_view` | The slide you are on with its code, what you picked and typed, and, when you want the agent to listen, how to wait for what you do next |
| `tour_cards` | Begins a tour, adds slides, or alters some, and refuses those that don't fit the code |
| `tour_changes` | Writes a tour of what differs from the last commit, for you to accept or reject, and lists its slides for the agent to say why |
| `tour_answer` | Puts an answer in the conversation on a card |

| wavescope's tool | Returns |
| --- | --- |
| `query_wavelet_context` | The exact lines of a file around one line, or with the medium and coarse bands, three resolutions |
| `get_summary_at_scale` | A range of lines compressed to its structure, in order of line |
| `get_important_positions` | The landmarks of a file, or of the whole workspace |
| `diff_wavelet_context` | How a file's structure changed between git revisions |
| `get_complexity_heatmap` | Each line's structural density |
| `get_cursor_context` | The exact lines around your caret, or with the medium and coarse bands, three resolutions |
| `get_cursor_important_positions` | The landmarks nearest your caret |

The cloud's tools count lines from 1, as editors do, and wavescope's count from 0. Paths may be relative to the workspace folder, and the hub refuses any path outside the workspace's folders.

wavescope answers a read around a line with three bands, the exact lines nearest it, the signatures further out, and the sections beyond, and with its strongest peaks, which mostly repeat the exact lines. The hub passes on the exact lines alone, which costs agents far fewer tokens. **Add the medium and coarse bands**, in the Coworkers pane, or `codecloud.agents.wavescopeBands` set to `all`, passes on everything, which helps agents find their way in a large codebase. wavescope lists a summary's lines by the strength of their peaks, and the hub puts them back in order of line. It names the files of a folder's landmarks from the folder searched, and the hub names them from the workspace, so they pass straight back to other calls.

The cloud shows where agents work. Each agent wears a badge of its initials beside the line it read, announced, or changed last, with a line saying what it is doing. What an agent reads through the hub gets a band that fades over four minutes, and a change no person made glows on its lines for a quarter hour, with a chip counting the lines added and removed. CodeCloud credits each change to the agent that read or announced its file last, and says the credit is a guess. Agents never move the camera, so a pin from `point_out` waits at its line until you click it. **Follow** keeps the camera on one agent until you move it, its line framed in the part of the view the panes leave, or its page whole when the agent read the whole file, and the Coworkers pane lists the agents, their pins, and what they did lately.

Every report an agent makes costs it tokens, so the **Reporting** buttons in the Coworkers pane, or the `codecloud.agents.reporting` setting, set how much agents report, from everything down to nothing. At every level the cloud still shows what agents read through the hub and the changes they make, which costs them nothing. Connected agents hear of a new level at once and list their tools again; the hub's instructions reach agents that connect afterwards.

| Level | What agents report |
| --- | --- |
| Full | Agents and their subagents report each file they start on and what they intend, and agents may leave pins and ask who else is at work |
| Agents | Agents report each file and what they intend; subagents stay quiet |
| Brief | Agents report once per task, without lines; subagents stay quiet, and agents can no longer leave pins or ask who else is at work |
| Off | No agent reports, and the reporting tools are withdrawn |

**Watching what they try out.** Agents that connect are asked to keep the tests and experiments they write in a folder of the workspace, so that their pages show in the cloud, with any model they make and list in the cloud file, and to say where to look. What runs in a shell doesn't show by itself. Tell an agent if you would rather not watch, or turn off `codecloud.agents.showTests`.

Each workspace keeps its port, so connected agents find the hub after VS Code restarts. Setting `codecloud.agents.address` to `0.0.0.0` lets agents in virtual machines, containers, or on other computers reach the hub, still with the token, and replacing the token from Connect an Agent shuts out every agent holding the old one.

## A model of your own

A model can give tours without an agent around it, by an API key or from a program on this computer. **Choose a model** in the Tours pane, or **CodeCloud: Choose a Model for Tours**, lists each provider's models, marks the one in use, and adds or removes providers.

| Provider | Needs |
| --- | --- |
| Anthropic | An API key |
| OpenAI | An API key |
| OpenRouter | An API key |
| Ollama on this computer | Nothing; Ollama's default address |
| LM Studio on this computer | Nothing; LM Studio's default address |
| Another OpenAI-compatible server | Its address, such as `https://api.deepseek.com` for DeepSeek, and a key when it asks for one |

The model reaches the agent hub as one more MCP client, so it shows in the cloud like any agent, and it needs the hub to be on. It reads the code through the hub's tools and changes no files, but it can propose changes on a tour. What you pick or type on a card of its tour is its next question. While it works, the Tours pane says so and can stop it, and shows what it said last, such as why its provider refused it. After 24 rounds of tools in one question it pauses, so you can ask it to go on. Each tour you ask it for begins a new conversation, and so does each other model you change to, which finds what was said before on the tour's cards.

Requests to Anthropic ask it to cache the conversation, so each turn after the first pays mostly for what is new, and CodeCloud's output channel shows how many tokens each reply read from the cache. The cache lasts five minutes between turns, or an hour with `codecloud.assistant.cacheLifetime` set to `1h`, which costs more to write and pays off when questions come further apart.

Keys go into VS Code's own password box, never into the cloud's view, and VS Code's secret storage keeps them out of the settings and the repository; removing a provider removes its key. The providers and the model chosen hold for every workspace.

## Current limits

| Current limit | Effect |
| --- | --- |
| Themes kept in `.tmTheme` files | Editor theme colors fall back to CodeCloud's own |
| Semantic highlighting from language servers | Drawn only on pages CodeCloud reads without an adapter |
| Control and declaration keywords | Share one color on pages |
| `#if 0` blocks in C and C++ | Colored as live code, though nothing in them counts as an include, a definition, or a use |
| Macros that open or close braces | Can misplace where a C or C++ definition ends |
| Names a C++ module re-exports | Count no uses toward the partition or module that defines them |
| R code that only running it explains | A generic such as `print(level)` does not lead to `print.level`, a path or a name built from variables leads nowhere, and `box::use` and R in Markdown or Quarto files are not read |
| Rust code that only its compiler explains | Names that a macro such as `include!` writes are left out, a method that `<Level as Draw>::draw` takes from a trait outside the cloud leads nowhere, and fields, enum variants, associated types, and functions within functions are not listed as definitions |
| Java code that only its compiler explains | A call on a lambda's parameter without a type, on an element of an array, or on what a type parameter stands for counts no use, a method with several overloads leads to the first, a field that shares a method's name goes by the method, setting a field is no use of it, and code that an annotation processor such as Lombok writes is not listed |
| Methods in Python, JavaScript, TypeScript, R, and Rust | A call through a value, as `level.draw()`, counts no use, since only running or compiling the code says whose method it means. Rust's `Level::draw` and `Self::draw` count |
| Go to definition outside Clojure | Matches names, so an overload or a name in another namespace can offer several choices |
| Go to definition in Clojure | Finds definitions the analysis reads, so names a macro makes, such as a record's `->Record`, find nothing |
| A definition's preview | Opens at the lines the last analysis found, so lines added above the definition since the file was last saved shift where it opens until the next save |
| The trail of jumps | Lasts while its cloud stays open; closing the cloud or VS Code empties it |
| Find and replace | Works in the file being edited, so only in files the cloud can edit, finds matches within a line, and counts up to 5,000 of them |
| History and highlighted-only languages | Read-only. The editor opens an earlier version of a file read-only too, through VS Code's Git extension |
| Clouds of thousands of pages | Read the first 6,000 source files, the cloud's own before those brought in from the Ignored list, and draw slowly while their layout settles |
| A large folder's first reading | Spreads across the processor's cores, on up to eight threads, when 32 or more files need analysis and the machine has three cores or more |
| Interrupting an evaluation | Needs a server that supports it; nbb cannot, and on JDK 20 and later nREPL stops a runaway thread only when the JVM runs with `-Djdk.attach.allowAttachSelf` |
| An agent on a tour | Hears what you pick and type only while it listens, which takes an agent that can go on running a command in the background once its turn has ended. One that can't hears you once you tell it to go on, in its own window |
| A tour of uncommitted changes | Lists no files outside the cloud, other than deleted ones, and none that were only moved. A new file can't be rejected, nor a deletion |
| Following an agent started in a terminal | Needs VS Code's shell integration in that terminal; without it, `F` or **Follow an Agent** follows the agent once it connects |
| Analysis after a change | Reads every file's facts again, which takes VS Code's extension host up to a second for 1,800 files, so changes that come together share one reading |
| A large cloud's minimaps | Those of languages CodeCloud reads come with the cloud and draw at once. Those VS Code colors, such as Go's, draw a few at a time as their text arrives |
| Shell tabs | Run through the pseudoterminal library VS Code ships, tested on Linux in VSCodium; where it cannot load, a shell tab reads lines from a VS Code terminal as a joined tab does |
| Tabs joined to VS Code's terminals | Read output through VS Code's shell integration, on by default for bash, zsh, fish, and PowerShell; without it, commands run but their output shows only in VS Code's terminal panel |
| Subagents in the Coworkers pane | Show once they report their work, which they do at Full reporting, so the counts of subagents stay at zero at other levels |
| Web pages and HTML files in grid cells | Their frames keep the wheel, so Ctrl+scroll over one reaches the page; the cell's − and + zoom it |
| Formatting without Calva | Indents as cljfmt does by default, leaving the spacing within lines as it is, and ignores a project's cljfmt settings |
| REPL tabs beside Calva | A REPL tab reaches the nREPL server Calva's jack-in started through its port file, so definitions made in either hold in both, yet keeps a connection, session, and namespace of its own; a Calva's REPL tab shares Calva's |
| Calva's REPL tab | Written against Calva 2.0.610 and tested with it; among several connections of one kind, it takes the session Calva routes the current editor to, or else the first |
| wavescope in C and C++ projects | Workspace-wide landmarks skip C and C++ files; one file at a time works |
| ChatGPT's app | Reaches only MCP servers on the internet, so OpenAI's models reach the hub through Codex |
| Credit for changes | A guess from which agent read the file last; while an agent is connected, a rename or a replace across files made in VS Code can count as an agent's change, as can a change made outside VS Code, in a terminal or another editor; a write under unsaved changes glows the whole file |
| The conversation with a model of your own | Lasts while VS Code runs; a cloud opened again goes on with the conversation its last tab left, and closing VS Code ends it |
| The editor's hovers, definitions, and uses | Come from the language extension VS Code runs for a page's language; on a page an adapter reads, an extension slower than half a second is passed over for a jump, which then goes by name. On a page without an adapter, a page's colors and definitions follow its saved and unsaved text, yet a language server that starts after half a minute answers once the file changes |
| Languages CodeCloud does not list | Read as pages in VS Code alone; the command line reads them from the EDN list `--languages` names, and the browser harness from its bundle. Their pages have no lines between them until an adapter reads them, a grammar's tokens color them without bracket pair colors, and a file that VS Code matches only by a pattern of several dots, such as `*.d.zig`, or by a glob in braces stays out |
| Extensions' Markdown preview scripts and styles | Run inside the window's page as written into it, so one that loads further files relative to itself can miss them, and one that calls VS Code's preview API finds none |
| Notebook outputs | Show as HTML, pictures, or text; outputs that need a renderer extension, such as interactive plots, show in VS Code alone |
| Markdown and notebook windows | Take new content while the cloud is in view; a change made with the cloud hidden behind the editor shows once the cloud comes forward |
| Web pages that forbid framing | Many large sites, sign-in pages, and Jupyter servers left at their defaults refuse to show inside another page, so their windows stay blank or show the browser's refusal; **Open in the browser** shows them |
| Plain http pages from other computers | VS Code's views may block them as mixed content; https pages and servers on this computer show |
| Views of other extensions | Custom editors, previews, and other views drawn by extensions cannot show as windows; their files' tabs open them in VS Code |
| Page commands | A VS Code command shows the page's file in place of the cloud until it finishes, so a command waiting on a notice it shows keeps the file in front until the notice closes |
| Pictures in Markdown windows | Show from the workspace folder and from https addresses |
| Models in the cloud | Built with Blender 4.0 and 5.3 on Linux; macOS and Windows are untried. Blender's own materials show as glTF has them, so nodes that calculate colors show only once baked into a picture. An open Blender takes about 250 MB, until ten minutes without a save |
| Compressed 3D models | A `.glb` file packed with Draco, meshopt, or KTX2 is not read, and a notice says so; export it without compression |
| Very detailed 3D models | A part of more than 50,000 triangles answers a click, but doesn't light up under the pointer |
| Models without tool calls | A server refuses a request offering tools to a model that cannot call them, and the Tours pane shows its answer; such a model can't give tours |
