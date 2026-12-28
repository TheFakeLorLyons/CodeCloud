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
| Version | 0.4.8, pre-alpha |
| Languages highlighted | 19, and in VS Code every language its extensions color |
| Languages read in depth* | 12 |
| Arrangements** | 8 |
| Color layers | 7 built in, plus any the cloud file defines |
| Environments | 8 built in, plus rooms described in settings |
| Source | 54,000 lines of Clojure and ClojureScript in 316 namespaces, 178 of them as `.cljc` files |
| Tests | 768 tests, 37,201 assertions |
| Download | 3.5 MB |
| Network use | None by default; analysis runs on the local machine, the agent hub and the server for HTML windows listen only on 127.0.0.1, a model you add for tours is reached only at its provider, and windows load only what you open in them |

> *Q: "What does 'in depth' mean?" \
> *A: In depth, above, refers to the fact that this program requires adapters for each language that you want to be able to edit in the cloud view. "Languages Highlighted" means it will interpret those files as source code, but it does not yet have the ability to edit the code from the cloud view. -Those programs are listed later in this readme. \
> **Q: "What is an 'arrangement'?"
> **A: An 'arrangement' here, refers to a ranking/sorting of the files based on arbitrary heuristics that I have incorporated with this program (a list of the base arrangements will be provided further down the readme). This program is designed to be extensible so that if you have the question "Which of my namespaces is making the most database calls?" The code should be able to follow whatever heuristic you think is fitting (ie, if it isn't included, you have to make it, but it shouldn't be too hard). The plan is to create more heuristics over time, as this is a major feature of this program.

| Codebase | Language | Files | Lines | Full analysis |
| --- | --- | --- | --- | --- |
| malli 0.20.3 | Clojure | 100 | 23,307 | 4.1 s |
| clj-kondo 2026.10.26 | Clojure | 490 | 55,573 | 4.8 s |
| Lua 5.5.1 | C | 103 | 52,880 | 6.2 s |
| LevelDB 1.23 | C++ | 134 | 29,405 | 5.6 s |

`node dist/cli.js summary` measured these times in a Linux container.

## Features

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
| Uncommitted changes | The **Changes** layer shades each page on its own by how many lines differ from the last commit, charcoal gray for none and bright green for the most. Changed code stands on colored boxes whatever layers are on, green behind added lines, yellow behind changed ones with the changed characters deeper, and a thin red seam where lines were removed. Holding Ctrl+Shift over a changed page with Changes on shows it as last committed, and Ctrl+Shift+D keeps the last commit beside it, column by column. The **Most changes** arrangement ranks pages by how many changes they hold, each edited spot counting once, and those with equally many by the lines they take |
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

![Up close at night, one namespace's code is readable while its neighbors recede](docs/cloud-night.png)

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

In VS Code, a file in any other language reads as a page of it whenever VS Code or an installed extension declares the language, by its extension, its file name, or the workspace's `files.associations`. The page goes by VS Code's name for the language in the legend, the Views pane, and the inspector, the Language layer marks it unclassified, and VS Code's own grammar for the language colors it, through the libraries VS Code colors with. Plain text, logs, and lists of ignored paths stay among the files the cloud leaves out, as do files no extension claims. The command line reads such languages from an EDN list given with `--languages`.

Markdown, EDN, JSON, YAML, TOML, CSV, XML, SVG, Mermaid, and text files join the cloud as pages of their text, without lines, and edit there as code does. The Views pane lists them under **File types**, apart from the languages, and each box hides its type's pages as a language's box does. Lock files that package managers write, such as `package-lock.json`, stay out.

## Controls

| Input | Action |
| --- | --- |
| Drag | Orbit |
| Right-drag or Shift-drag | Pan |
| Scroll | Zoom toward the pointer; past editor size, open the file at that line; over a pinned page, scroll it |
| Click a page or folder cloud | Bring it closer |
| Double-click | Fly there |
| Ctrl-drag or Alt-drag | Move a page |
| Click a window | Use it until the pointer leaves it |
| Drag a window's bar | Move the window |
| Click a part of a model | Mark the lines that made it; a double-click brings them beside it |
| Drag a grid cell's header | Trade places with the cell it is dropped on |
| Drag a grid cell's tab | Move it to the cell it is dropped on |
| Drag the gap between grid cells | Resize the cells beside it, each column's rows on their own; double-click it to even them |
| Ctrl+scroll over a grid cell (Cmd on macOS) | Zoom that cell alone, from half the editor's size to three times it |
| Ctrl-click or Cmd-click a name | Fly to its definition, from an earlier commit to where it is now |
| Ctrl+Shift-click or Cmd+Shift-click a name | List the places that use it, where a VS Code extension knows them |
| Alt+Left and Alt+Right, or the mouse's back and forward buttons | Go back along the jumps to definitions, files, folders, and slides, or forward again |
| Hold Ctrl or Cmd over readable code | Light a name gold and preview its definition, or light a bracket's partner, a keyword's form, or a literal's collection |
| Hold Ctrl+Shift or Cmd+Shift over a changed page, with **Changes** on | See it as last committed: removed lines come back on red, changed lines show their old text, and added lines hide behind a green seam, or stay after the old ones, marked `+`, with **Ctrl+Shift hides new code** unchecked in the Arrange panel |
| Ctrl+Shift+D or Cmd+Shift+D over a changed page, with **Changes** on | Keep the last commit beside it, or put it away. Each column of old code stands left of its column of new code, a line on the same row in both, and gray marks the rows one side lacks. Several pages can be side by side at once, and one being edited shows alone until you stop. Over any other page the keys are VS Code's |
| Ctrl+Shift+D or Cmd+Shift+D over a page of an earlier commit | Keep the code now beside it, whatever layers are on, or put it away. Stepping or playing changes the old code on the left |
| Scroll while a preview shows | Scroll through the previewed file, the preview growing to the window's height first; over a grid cell, the wheel zooms the cell and the preview closes |
| Click readable code | Edit in place; Esc closes the find, clears results and notices, then stops |
| Ctrl+F while editing, or over a page brought closer (Cmd+F on macOS) | Find in the file |
| Ctrl+H (Cmd+Alt+F on macOS) | Find and replace in the file |
| Enter and Shift+Enter in the find, or F3 and Shift+F3 | The next or previous match; Enter in the replace field replaces the current match |
| Ctrl+Alt+Enter in the find | Replace every match |
| Alt+C, Alt+W, Alt+R in the find (Cmd+Alt on macOS) | Match case, whole words, regular expressions |
| Tab while editing Clojure | Format the top-level form at the caret; with a selection, or in other languages, indent |
| Shift+Tab while editing | Outdent |
| Shift+Alt+F while editing | Format the whole file |
| Ctrl+Enter while editing | Evaluate the selection, or the form at the caret |
| Ctrl+Shift+Enter while editing | Evaluate the form enclosing the caret |
| Alt+Enter while editing | Evaluate the top-level form, or the form inside a `(comment ...)` |
| Ctrl+Alt+Enter, Shift+Alt+Enter, or Ctrl+Shift+Alt+Enter while editing | Evaluate the enclosing form, the top-level form, or the file up to the caret, closing the brackets open there |
| Ctrl+Alt+C, then Enter or Shift+Enter, while editing | Load/evaluate current file, alone or with its requires/dependencies |
| Ctrl+Alt+C, then Ctrl+Alt+D, while editing | Interrupt the evaluations |
| Right-click | Actions for the page, window, folder, or sky, or for a file or folder in the Views pane |
| Ctrl+click on a file or folder in the Views pane (Cmd on macOS) | Go to it in the cloud |
| Ctrl+Alt+R (Cmd+Alt+R on macOS) | Run a command from any extension for the page in hand, even while a pane holds the keyboard |
| `V`, `A`, `C`, `T` | The Views, Arrange, Coworkers, and Tours panes, opened or closed |
| `/`, `N`, `L`, `R`, `G`, `H`, `I`, `F`, `?` | Search, names only, hide the dependency lines, REPL, grid, auto-hide the toolbars, hide the inspector, follow an agent or stop, legend |
| `[` and `]` | Close the cloud up or open it out |
| The sky button | Click for the next environment, or rest the pointer on it and pick one from the list |
| Home, or Ctrl+Alt+H | Show the whole cloud |
| Left and right arrows, during a tour | The slide before or after; Home shows them all |
| Up and down arrows, during a tour | Another tour of the folder |
| Page Up and Page Down, or the wheel over the code, during a tour | Scroll code too long for the board |
| 1 to 9, during a tour | Press the card's buttons, as numbered |
| A click on a slide's code, during a tour | Type there. The keys of the cloud's editor work, and Esc gives the arrows back to the slides |
| A click on the ⋯ between two parts, during a tour | Show the lines left out |
| A click on a file's name, or on the cloud at its end, during a tour | Go to the file in the cloud, from where Alt+Left returns to the slide |
| Drag or scroll in a slide's view of the cloud, during a tour | Turn it, or go nearer; double-click goes back to what the slide shows |
| Right-click on a slide's code, during a tour | The menu its page has in the cloud |
| Click in a card's box, during a tour | Type to the agent that gives the tour; Enter sends, Shift+Enter starts a line, and Esc leaves the box |
| Ctrl+click on a name, during a tour (Cmd on macOS) | Its definition, on the slide; **Back** returns to the slide's own code |
| Drag the bar between code and card, during a tour | Give either more room; double-click it to even them |
| Esc, during a tour | Stop typing, then leave the tour for the cloud, which is as you left it |
| Left and right arrows, Space | Step through history, play it. A click anywhere on the history bar shows the nearest commit |
| Ctrl+- and Ctrl+= (Cmd on macOS) | Zoom from a file into its cloud and back |

![You can edit the source code in cloud mode!](docs/ex/demo.png)

## Editing in the cloud

Click readable code on any page and start typing. Each change goes to VS Code's document unsaved, so saving, undo, and every other tool treat it like typing in the editor, and the caret stays put while you click around the cloud. A line wider than a page's 100 columns wraps onto the rows below it as it is typed, each later row starting at the line's indent, and a click on any of its rows places the caret along it.

Brackets and double quotes come in pairs as you type them, and typing a closing one where it already stands steps over it, unless VS Code's `editor.autoClosingBrackets` is `never` for Clojure. A bracket or quote typed over a selection wraps it, and Backspace between an empty pair takes both. Inside strings and comments, and after a backslash, every character goes in as typed.

Enter starts each Clojure line where cljfmt puts it, the rule Calva's formatter follows, and inside a string it lines the new line up under the opening quote, as docstrings do. Tab formats the top-level form at the caret and Shift+Alt+F the whole file, through Calva's formatter when Calva is installed, so the project's cljfmt settings apply; without Calva, CodeCloud indents as cljfmt does by default. A format is one change, which undo takes back. The bracket beside the caret and its partner light up, and turn the color of errors when they do not match.

Problems VS Code knows of, such as clj-kondo's warnings through Calva or clojure-lsp, underline the code they cover, red for errors, amber for warnings, and blue for information. Rest the pointer on the line to read them, even while editing.

The new file button on the toolbar, and **New file** in the right-click menus of pages, folders, and the sky, make a file. VS Code's input box asks for its path, starting in the folder you are working in, and makes any folders the path names. A Clojure file starts with the `ns` form its place implies, and its page comes closer with the caret ready below that form.

## Finding and replacing

Ctrl+F, or Cmd+F on macOS, opens a find bar at the top right of the view, under the toolbar, over the file being edited, seeded with the selected text or the word at the caret, as VS Code's find is. With no file edited, it puts the caret into the page brought closer first, at the code under the pointer or at the top of the file. Each match on the page sits in a light green box, the current one in a stronger box, and the count beside the query says which match is current. Enter and Shift+Enter, F3 and Shift+F3, or the arrows step through the matches, going round at either end, and the camera glides to a match off the screen.

The switches inside the query field match case, whole words, and regular expressions, also by Alt+C, Alt+W, and Alt+R, or Cmd+Alt with the letter on macOS. Whole words follow the file's language, so in Clojure `moisture` finds nothing whole in `soil/moisture`, a name of its own.

Ctrl+H, Cmd+Alt+F on macOS, or the chevron at the bar's left shows the replace row. Enter there replaces the current match and moves to the next, and Ctrl+Alt+Enter or the replace all button replaces every match as one change, which one undo takes back in the cloud and in VS Code's editor alike. With regular expressions, `$1` to `$9` in the replacement stand for the groups, `$&` for the whole match, and `\n` and `\t` for a new line and a tab. Escape closes the bar and gives the keys back to the page. Search for namespaces, on `/`, works as before.

## The inspect key

Hold Ctrl, or Cmd on macOS, over readable code and the token under the pointer lights up. A name the cloud defines glows gold, and its definition opens beside the pointer whole, with its namespace, file, and line numbers, colored as the pages color code. The preview is a window onto the definition's file: while the pointer rests on the name, the wheel scrolls it down past the definition or up above it, growing it to the window's height before its lines move, so a peek can read the whole file without a jump. Over a cell of the grid, the wheel zooms the cell instead, and the preview closes. The preview shows the definition a Ctrl-click on the name goes to, so a click on the gold name flies there. Moving to another name swaps the preview, and moving off the name or letting go of the key closes it.

Other tokens light what belongs with them. A bracket glows with its partner, a keyword lights the form it names, such as its value in a map, and a reader mark lights the form it marks. A number, string, or other literal lights the brackets of the collection holding it and the name of the call it feeds, and a name defined nowhere in the cloud, such as a library's or a local's, draws stronger. In Clojure, a name is found through its namespace's aliases and refers, so `str/join` finds nothing when `str` stands for `clojure.string`, and a local of the same name as a definition elsewhere stays a local. Brackets and names light in every language. In other languages a name the file's imports leave open can also glow for a definition of the same name, and the preview waits up to half a second for VS Code to say which one is meant.

Each jump to a definition joins a trail, walked as a browser walks its history, and so does each file or folder the Views pane goes to, and each slide of a tour. Alt+Left, the mouse's back button, or the back step under the cloud's name flies back to the view the jump left, and Alt+Right, the forward button, or the forward step takes the jump again, so a run of jumps two, three, or more deep can be walked back and forward. Each step is named for the function, line, file, folder, or slide it goes to. A new jump from partway back drops the jumps ahead of it, as a browser drops its forward pages. A jump from an earlier commit leads to the code now, or to where the code was when it is gone, and the step back returns to that commit.

The preview draws its code at the zoom of the grid cell the name is in, and at the editor's size over the cloud. **Preview definitions while Ctrl is held**, under **Code peeking** in the Views pane, or the `codecloud.definitionPreview` setting, turns the preview off while the glow, Ctrl-click, and the trail stay.

The key reaches into the Views pane too. Over a file or folder in its tree, the name glows gold, and a click goes to it in the cloud, flying to a file's page or framing a folder's pages, which show first when the view hides them. **Go to it in the cloud**, at the top of a file's or folder's right-click menu there, does the same.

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

The windows menu also lists the files VS Code's tabs show. A click flies to a text file's page, opens an image, PDF, or notebook in a window, as its tab shows it, and shows any other file in VS Code.

## Windows and the grid

A window floats in the cloud beside the code and shows a web page or a file from the workspace folder. The toolbar's windows button opens a menu with a field for a web address, a choice of file, the open windows, each flown to by a click, and VS Code's tabs. **Open in the Cloud**, in the right-click menus of VS Code's explorer and of an editor's title, shows the file clicked in a window of its cloud, **Open its preview**, in the right-click menu of a Markdown, HTML, or SVG page, shows the page's file the same way, **Pin next to its preview** there pins the page and its preview side by side in the grid's first two cells, opening the preview when it is not open, and **Pin next to its source**, in the preview's own menu, does the same from the other side, and **Show a Web Page in the Cloud** asks for an address. A port alone, such as `1971`, in either place stands for `http://localhost:1971`.

| Window | Shows | Kept current |
| --- | --- | --- |
| Web page | The page at its address, a local server's reached as VS Code reaches it, through a forwarded port in a remote workspace | By its reload button |
| HTML file | The page with the scripts, styles, and pictures beside it, from a server that listens on 127.0.0.1 and answers only under a random path | When any file in its folder changes |
| Markdown | The document as VS Code's own Markdown preview renders it, with the plugins, scripts, and styles extensions add to that preview, such as one drawing Mermaid diagrams, and no script the document holds, or as the cloud renders it where VS Code cannot | As it is typed in VS Code's editor, in place |
| Notebook | Each cell as VS Code reads the notebook, Markdown cells rendered as the preview renders them, code cells with the outputs VS Code holds, each in its richest kind of HTML, picture, or text | As its cells change or run in VS Code |
| PDF | Each page, drawn by pdf.js as it scrolls near the view | When the file changes |
| Image | PNG, JPEG, GIF, WebP, AVIF, BMP, and SVG | When the file changes |

A Markdown or notebook window shows a page the window's local server serves at the file's own address, so pictures beside the file load. The page runs only the scripts extensions add to Markdown previews, as they ship, and tells them when its content changes, as VS Code's preview does.

A click on a window hands it the pointer until the pointer leaves it. A window drawn smaller than its own size lays its page out at the size it shows while it holds the pointer, so its scroll bars, text, and links answer as in a browser at any display scale.

A window for a server on this computer waits while nothing answers at its port yet, trying each second for five minutes, so a window opened beside the command that starts its server shows the page once the server is up. All pages of a VS Code window share its graphics, so a 3D page that crashes them takes the cloud's drawing along. The cloud comes back by itself, within seconds, or after about two minutes when they crashed twice. A web address in the REPL pane's output is a link, and a click shows its page in a window.

The Views pane lists the open windows under its folders. A window's box hides it from the cloud while it stays open, and a hidden window pinned to the grid still shows in its cell; a click on a window's name shows it and flies there.

A window faces the camera wherever it floats. A click on it lets the pointer through, so its page scrolls and its links, buttons, and fields work, until the pointer leaves it. Dragging its bar moves it, its buttons reload it, pin it to the grid, open it in VS Code or the browser, and close it, and a double-click flies to it. Each cloud remembers its windows and where they float.

**Pin to the grid**, in the right-click menu of a page or a window, fixes it to the screen in a cell of its own beside up to three others, as VS Code splits its editors. One fills the view, two share it in columns, a third stacks with the second on the right, and a fourth makes two rows of two. The REPL pane's pin button pins the REPL or terminal it shows in the same way.

A cell holds tabs, as an editor group does. **Pin as a tab beside**, in the same menu while the grid has room, adds the page or window to the cell clicked last, or to the last cell, and once the grid holds four cells, **Pin to the grid** puts it there as well. A click on a tab shows it, its × sends it back to the cloud or the REPL pane, and dragging it onto another cell moves it there. Its right-click menu also moves it to a cell of its own or beside another cell's tabs, and closes a REPL or terminal for good. Dragging the empty part of a cell's header onto another cell trades their places, dragging the gap between cells resizes them, the rows of each column on their own, and a double-click on the gap evens them out.

Each cell zooms on its own, from half the editor's size to three times it, by Ctrl+scroll over it, Cmd+scroll on macOS, or by the zoom control in its header. The control's − and + take a step, its slider moves through the range, a double-click on the slider sets the editor's size again, and a percent typed in its box sets that zoom. A definition previewed from a cell draws at the cell's zoom. A pinned page shows its code in one column at that zoom, the scroll wheel scrolls it, and a click on its code edits it as anywhere in the cloud. A pinned window works as it does in the cloud, laid out narrower and drawn larger as its cell zooms in, and a REPL or terminal takes the keyboard in its cell, its text growing with the zoom. A page's header opens its file in VS Code and a window's reloads it. `G`, or the toolbar's grid button, which counts what is pinned, shows and hides the grid, and each cloud remembers what its grid holds, each cell's zoom, and where its borders stand. **Auto-hide the toolbars**, in the Views pane, hides the toolbar, the cloud's name, and the timeline until the pointer reaches the top or bottom edge, as a taskbar hides, and the grid fills the whole view meanwhile.

## Models

A model stands in the cloud, before the pages and in front of whatever sky there is. The cloud file names them:

```clojure
{:models ["scene.py"
          {:file "made/hills.glb" :scale 20 :around? true}]}
```

A `.glb` or `.gltf` file shows as it is. A Python script runs in [Blender](https://www.blender.org), which stays open without a window, so a scene the size of the lighthouse below changes about a second after you save its code, or a picture, a linked `.blend` file, or data that Python opened for it. VS Code asks once before it runs, and its status bar tells when a build is under way. `:run` names another program to build a script with, and [the guide to makers](runners/README.md) says what it has to do.

[The lighthouse](examples/lighthouse-scene/blender/README.md) comes with CodeCloud as an example to start from: five short files, a sea that moves, and a beam that turns. **CodeCloud: Open the Lighthouse Example** puts a copy in a folder you choose and opens its cloud.

A click on a part of a Blender scene marks the lines that made it, strongest the one that says most. A double-click brings that page up beside the part, where it can be edited. In turn, the pointer or the caret on a line lights up what the line made, and inside a function that only shapes something, such as the waves of a sea, whatever it shaped. The right-click menu of a part goes to each of its lines, builds the model again, and hides it, and so does its box in the Views pane. A hidden model costs nothing, and its program stops.

A meter is as tall as ten lines of code, and taller where a large cloud would dwarf the model. `:scale` sets how many lines it is. A model stands in the middle, with the pages above and behind it. One with `:around? true` has the cloud in its own middle instead, for landscapes and rooms of your own.

A mistake in the script leaves the last model standing, says what went wrong, and marks the line in VS Code.

## Tours

A tour is a slideshow of code. It stands on a whiteboard in the place of the cloud, a blackboard by night, and each slide has its code on the left, scaled to fit, and a card about it on the right. A slide can show several parts of a file, and of several files, leaving out what lies between them. The first slide shows all the others small. Click one to go to it, or walk through them with the arrow keys.

**From a slide to the cloud and back.** The button at the end of a file's name goes to the file in the cloud, and a right-click on the code has the menu that the page has there. What you choose from it that needs the cloud leaves the tour, and the rest is done on the slide. Slides are on the trail of jumps, so Alt+Left or the mouse's back button goes from the page back to the slide, from there to the slide you saw before it, and in the end to the cloud where you started the tour.

**The thing itself on a slide.** A slide can show the cloud above its code, or in its place: a model with some of its parts lit up, a page set apart with those it is tied to, or a folder. Drag to turn it, scroll to go nearer, and double-click to go back. The button in its corner goes to the same place in the cloud, which otherwise stays as you left it.

A slide can also propose a change, with the old lines in red and the new ones in green. **Accept** makes it, **Modify** makes it and puts the caret in it for you to go on, and **Reject** leaves the code alone. A card can have other choices too. The change is saved when you leave the slide, and until then the file is only changed, so you can edit it further. **Undo** takes it back as long as nobody has changed those lines since, or after **Modify** along with what you typed there. Ctrl+Z in VS Code takes it back too. A file with unsaved changes of your own from before is never saved for you. On the first slide, which marks how each card stands, you can choose several cards, or all of a kind, and accept them together. What you pick is written beside the tour, in a file ending in `.answers.edn`, where an agent can read it.

Click in the code of a slide and type, as anywhere in the cloud. What you type is in VS Code's undo history and is saved when you leave the slide, as a change is. Typing in the green lines makes the change first, as **Modify** does. A part grows as you type in it, and opens where the caret comes to lines that the slide leaves out, so you never type out of sight. Finding and evaluating work there too, and Ctrl+click on a name shows its definition in the slide's place.

**Review what has changed.** **Review N changed files** in the Tours pane makes a tour of everything that differs from the last commit, as does **CodeCloud: Review Changes as a Tour** in the command palette. **Review its changes** in the menu of a page or a folder takes only those. The changes are in the files already, so **Accept** leaves them, and **Reject** puts the committed code back, which **Undo** takes back. A slide is about a definition, a file, or a folder, and a change made alike in many places, such as a new name, is one slide. On the first slide you can accept many at once without looking at each. When you ask again, slides whose change is the same keep your answers. A new file is only shown, and the last slide names the files that are gone. The tour is a file, `tours/uncommitted.tour.edn`, which you may want in `.gitignore`.

**Add to a tour**, in the menu of a page, puts the page, or the lines selected on it, on a slide of a tour you choose, or of a new one. The tour's file opens beside the cloud for you to write what it is about.

A tour is one file, whose name ends in `.tour.edn`, anywhere in the cloud's folder. The Tours pane lists those it finds, and **Write one yourself** makes one to start from. When a new tour appears, CodeCloud asks whether you want to follow it, and nothing starts by itself. While a tour is open, the board follows its file as it is saved, and names the line of a mistake in it. A tour that you leave goes on at the same slide the next time, and the pane says which one that is. After the last slide it begins again.

**Ask for a tour.** Type what it should be about in the Tours pane, or right-click a page, a folder, or selected code and choose **Ask for a tour of this**. Then press Enter, or **Ask a connected agent**. Under the button stand the agents that are connected, and a model of your own if you have chosen one. The one marked is asked: the agent you follow, or else the one that connected last, until you click another. If it runs in a shell tab of the cloud, the request is put in its prompt, for you to send. If it runs elsewhere, the request is copied, for you to paste there. With no agent connected, the button offers the ways to connect one, as **Connect an agent** does, and **Claude Code here** among them starts Claude Code in a shell tab with the request as its first message.

**Talk on the cards.** Each card has a box to type in. The agent hears what you type, and its answer shows on the card. It can also change what the card proposes, or add slides. It never turns the page: the number in the corner rises, and an answer on another slide is told on the one you are on. Above the box stands who hears you, and whether they wait for you, are at work, or have left. **Shell** shows the agent's shell over the board, when it runs in one of the cloud's.

A card of the kind **sketch** only shows an idea, in a dashed border. It is made real when you accept it.

**Let the agent write**, on the first slide, starts off. While it is off, everything the agent proposes waits for you to accept it. While it is on, a change it newly proposes is made at once, and you can undo it on its slide. Sketches still wait. The switch goes back off when the tour closes. It covers changes made through the tour: an agent in a terminal also has editing tools of its own, under its own permissions. When it uses them on the tour's code, a notice says that the change came from outside the tour.

An agent needs no connection for any of this. It can write the tour's file, read the answers beside it, and wait for the next one, from any terminal. Connected to the hub, it gets tools that also check each slide against the code and tell which slide you are on.

[tours/README.md](tours/README.md) describes the file, and [how-codecloud-works.tour.edn](tours/how-codecloud-works.tour.edn) beside it is a tour of CodeCloud's own code.

## Commands for a page

**Run a command…**, in a page's right-click menu, lists first the commands that matter most for the page's language, when their extensions are installed. A Clojure page offers CodeCloud's and Calva's **Load/Evaluate Current File and Its Requires/Dependencies**, Calva's **Run Custom REPL Command**, where Clay's snippets live, and Calva Power Tools' Clay commands, and a Quarto page offers Quarto's **Preview**. **Open the command palette…** follows, last or alone, and lists every command VS Code's extensions offer, labeled as the command palette labels them, running the one chosen as though from the page's own editor. The file shows in the editor group holding the cloud, its caret where the cloud's caret stands or at its first line, the command runs, and the cloud returns once it finishes. Commands that act on the editor's file, as Calva's and Calva Power Tools' **Clay: Watch file** do, act on the page this way. **CodeCloud: Run a Command for the Page**, Ctrl+Alt+R or Cmd+Alt+R in the cloud, offers the whole list for the page in hand, the one being edited, brought closer, or under the pointer, without the right-click; the menu shows the keys beside **Open the command palette…**. The sky's right-click menu has a **Run a command…** of its own, offering Calva's **Start a Project REPL and Connect** and **Connect to a Running REPL Server** in the cloud's root before VS Code's own command palette, and a folder's right-click menu has one offering them in that folder, such as **… in src/server**, so Calva skips its menus of project roots and types. A featured command names the folder through variables in its args, `${folder}` for the folder's full path, `${relativeFolder}`, and `${projectType}` for Calva's kind of project there, read from its `deps.edn`, `project.clj`, `shadow-cljs.edn`, or `bb.edn`, and a folder that cannot fill them leaves the command to ask as it would from the palette. The cloud answers those keys itself, before VS Code and any extension's keybindings see them, so they work while a pane holds the keyboard as well.

**Commands of your own.** The cloud file's `:commands` stand in every page's menu, to start a program, run the tests, or show what a file makes:

```clojure
{:commands [{:title "Serve this folder"
             :shell "python3 -m http.server 8000 --bind 127.0.0.1"
             :window 8000}
            {:title "Clay: show this file"
             :command "calva.runCustomREPLCommand"
             :args {:snippet "(scicloj.clay.v2.api/make! {:source-path \"$file\"})"}
             :window 1971}]}
```

Each has a `:title`, and either a `:shell` line, which runs in a terminal of its own in the cloud's folder, or a VS Code `:command` with any `:args` a keybinding would give it. In a `:shell` line, `${file}`, `${relativeFile}`, and `${line}` become the page's place. A `:window`, a web address or a port alone, shows in a window once the command runs, waiting for a server the command starts. The setting `codecloud.pageCommands` takes the same in JSON, for commands you want in every cloud.

## What the cloud leaves out

**Ignored**, at the foot of the Views pane and closed until opened, lists what the cloud leaves out, from folders and files git ignores and folders CodeCloud always passes over, such as `node_modules` and `.venv`, to what the cloud file's `:ignore` names and files of a kind CodeCloud does not read, such as `.gitignore` or a Markdown note. Each says which, and pictures, archives, and other files holding no text stay off the list. A folder opens to what it holds, and a box brings a folder or a file into the cloud, a file of a kind no language claims as plain text. Its pages show gray in a plain cloud, the inspector says why, and a box inside a chosen folder stays checked until the folder's box is cleared. Each cloud remembers what was brought in, and its own files come first under the limit on how many files a cloud reads.

## The REPL

`R` or the toolbar's REPL button opens a pane over the sky, which drags by its header, resizes from any edge or corner, and remembers its place. Each tab holds a REPL or a shell, and the + button adds either, Claude Code in a shell of its own, or a tab joined to a terminal VS Code already has open. The pin button moves the tab shown into a cell of the grid, where it works as in the pane, and **Bring it back here**, in the pane, returns it. A REPL or shell the grid held starts afresh in its cell when VS Code opens the cloud again, a REPL connecting to its server as before.

A REPL tab connects to the nREPL server whose port file, `.nrepl-port` or `.shadow-cljs/nrepl.port`, sits in the cloud's folder or a folder above it, as nREPL, Leiningen, nbb, shadow-cljs, and Calva's jack-in write them. Without one, type a port such as `7888`, or `host:7888`, and press Enter. The pane follows the page you clicked last, so code typed there runs in that page's namespace, and when the REPL has not loaded the namespace yet, its `ns` form goes first. The load button in the pane's header loads/evaluates current file and its requires/dependencies within the cloud.

With Calva installed, the + button also offers Calva's REPL, a tab that joins the REPL Calva has connected through Calva's extension API, so the cloud and Calva's output window share one session. Code from that tab, and from the pages while it evaluates, runs in Calva's ClojureScript session for a `.cljs` file and its Clojure session for a `.clj` file, Calva choosing for other files, and shows in Calva's output window under CodeCloud's name. What Calva evaluates from its own editors and output window shows in the tab in turn. A tab opened before Calva connects joins once it does, and leaves when Calva's last REPL disconnects. Its stop button stops the tab's evaluation on Calva's nREPL server, then runs Calva's interrupt command, which stops the rest of what Calva runs.

| In the pane | Effect |
| --- | --- |
| Enter | Evaluate what was typed once its brackets and strings close; until then, a new line |
| Shift+Enter | A new line |
| Up and down arrows | Earlier and later inputs |
| Ctrl+C with nothing selected, or the stop button | Interrupt what is running |
| Esc | Give the keys back to the cloud |

While editing a page, the keys in **Controls** evaluate code as Calva's keys do, from the form at the caret and the form enclosing it to the top-level form, code up to the caret with its brackets closed, and the whole file, alone or with its requires/dependencies. Cmd works for Ctrl on macOS. Code runs in the namespace its file's `ns` form names, or in `user`, `cljs.user` for a `.cljs` file, when the file has none. Each result shows after its code, a value as `=> value` and an error as its message, until the file changes or Esc clears it, and a form left unclosed holds up only itself. A `.cljs` file evaluates in whatever runtime the server holds, so ClojureScript-only code needs a ClojureScript REPL, such as nbb's or shadow-cljs's.

The same evaluations work in VS Code's own editor for a Clojure file inside a cloud, through that cloud's REPL, with the same keys, which stand aside while Calva's keybindings are on. Esc in an editor showing results clears them there too.

A shell tab is a terminal, drawn by xterm.js in the colors and font of VS Code's terminal and run in the cloud's folder by the pseudoterminal library VS Code itself ships, with the shell VS Code's terminal starts. Programs draw in it as in VS Code's terminal, colors, menus, and cursor moves included, so Claude Code takes its arrow keys and shows its own colors, and an editor or `htop` works as well. Every key goes to the program but F1, Ctrl+P, and Ctrl+`, which reach VS Code; Ctrl+C copies while text is selected and interrupts otherwise, and Ctrl+V pastes. Where that library cannot load, a shell tab runs in a VS Code terminal instead and reads lines, as a joined tab does.

**Claude Code**, in the + menu, **Start Claude Code here**, in the Coworkers pane while no agent is connected, and **CodeCloud: Start Claude Code in a Shell Tab** open a shell tab that starts `claude`, or the command `codecloud.agents.claudeCommand` names, with the hub given to it, so it connects whether or not the hub was registered with Claude Code, and the cloud follows it once it connects. The hub's address and token reach Claude Code in a file in this workspace's extension storage, readable by you alone where the system allows, which CodeCloud deletes when the hub stops. While Claude Code is at work in a shell tab, or on its way to connect, they show that tab instead of starting another, and a Claude Code connected from outside the cloud is followed instead. To run a second one, open a **Shell** and start `claude` there, which connects only where the hub was registered.

A tab joined to one of VS Code's terminals runs commands there and reads their output, exit codes, and working folder through VS Code's shell integration. Commands typed into VS Code's own terminal panel show in the tab too. While a command runs, a line typed into the tab goes to it as input, so the tab answers a prompt or talks to a REPL started in the terminal. Lines cannot show a program that draws over the screen, so a program `codecloud.shell.fullScreenCommands` names shows in VS Code's terminal at once, and once any other starts drawing over the screen, the tab says so and shows VS Code's terminal, where it runs. Keys the pane does not answer, such as the command palette's, still reach VS Code.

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
| `tour_view` | The slide you are on with its code, what you picked and typed, and how to wait for what you do next |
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

An agent shows in the Coworkers pane the moment it connects, before it reads anything, so **Follow** takes it up from its first step, and a line under the cloud's name says which agent the camera follows. The pane counts the agents connected, as the toolbar's badge and the status bar do, and a mark of its own beside each agent shows how it stands. A ring with a check means connected and ready, with no task taken yet; a turning arc, at work, with what it said it does; a pause, connected and idle; an arrow, its connection dropped and coming back, which takes Claude Code a second or two; and a crossed ring, disconnected, for ten seconds before it leaves the list. Under each agent, the pane counts its subagents at work and those it created. An agent connecting again takes its own place, so it counts once.

Starting `claude`, `codex`, `opencode`, or `gemini` in a shell tab or in any of VS Code's terminals with shell integration makes the cloud follow that agent once it connects, and Claude Code connects as it starts, before any prompt, when CodeCloud started it or when the hub was registered for the folder it starts in. Claude Code keeps a registration at its local scope by exact folder, so a `claude` typed in a subfolder does not find it. When no agent connects within twenty seconds, the line says so and offers the ways to connect one. `F`, **CodeCloud: Follow an Agent**, or **Follow the next agent to connect** in the Coworkers pane follows the agent that connected last, or waits for the next, and `F` again or Esc stops.

Every report an agent makes costs it tokens, so the **Reporting** buttons in the Coworkers pane, or the `codecloud.agents.reporting` setting, set how much agents report, from everything down to nothing. At every level the cloud still shows what agents read through the hub and the changes they make, which costs them nothing. Connected agents hear of a new level at once and list their tools again; the hub's instructions reach agents that connect afterwards.

| Level | What agents report |
| --- | --- |
| Full | Agents and their subagents report each file they start on and what they intend, and agents may leave pins and ask who else is at work |
| Agents | Agents report each file and what they intend; subagents stay quiet |
| Brief | Agents report once per task, without lines; subagents stay quiet, and agents can no longer leave pins or ask who else is at work |
| Off | No agent reports, and the reporting tools are withdrawn |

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
| Another OpenAI-compatible server | Its address, and a key when it asks for one |

The model reaches the agent hub as one more MCP client, so it shows in the cloud like any agent, and it needs the hub to be on. It reads the code through the hub's tools and changes no files, but it can propose changes on a tour. What you type on a card of its tour is its next question. While it works, the Tours pane says so and can stop it, and shows what it said last, such as why its provider refused it. After 24 rounds of tools in one question it pauses, so you can ask it to go on. Each tour you ask it for begins a new conversation.

Requests to Anthropic ask it to cache the conversation, so each turn after the first pays mostly for what is new, and CodeCloud's output channel shows how many tokens each reply read from the cache. The cache lasts five minutes between turns, or an hour with `codecloud.assistant.cacheLifetime` set to `1h`, which costs more to write and pays off when questions come further apart.

Keys go into VS Code's own password box, never into the cloud's view, and VS Code's secret storage keeps them out of the settings and the repository; removing a provider removes its key. The providers and the model chosen hold for every workspace.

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

## Commands

| Command | Action |
| --- | --- |
| Enter Cloud View | Open the current file's cloud, or offer to create one |
| Zoom Out Toward the Cloud, Zoom Back In | One step of the zoom keys |
| Create Cloud Here, Edit Cloud Settings, Refresh Cloud | Make, open, or reread a cloud file |
| Open the Lighthouse Example | Put a copy of the example in a folder you choose, and open its cloud |
| Show Only These in the Cloud, Hide in the Cloud, Show Everything in the Cloud | Filter from the explorer |
| Open in the Cloud | Show an HTML, Markdown, PDF, or image file in a window of its cloud |
| Show a Web Page in the Cloud | Show a web address, or a port on this computer, in a window of the cloud in front |
| Run a Command for the Page | Offer every command extensions contribute and run the one picked for the page in hand, as from its editor; Ctrl+Alt+R in the cloud |
| Connect an Agent | Connect an MCP client to the agent hub, copy its address or token, or replace the token |
| Start Claude Code in a Shell Tab | Open a shell tab in the cloud in front that starts Claude Code, and follow it once it connects |
| Review Changes as a Tour | Go through what changed since the last commit in the cloud in front, to accept or reject it |
| Follow an Agent | Follow the agent that connected last in the cloud in front, or the next to connect; `F` in the cloud |
| Choose a Model for Tours | Choose a model of your own to give tours, or add or remove a provider |
| Evaluate the Form at the Caret, Evaluate the Enclosing Form, Evaluate the Top-Level Form | Evaluate from VS Code's editor through the cloud's REPL |
| Evaluate the Enclosing Form up to the Caret, Evaluate the Top-Level Form up to the Caret, Evaluate the File up to the Caret | Evaluate up to the caret from VS Code's editor, closing the brackets open there |
| Load/Evaluate Current File, Load/Evaluate Current File and Its Requires/Dependencies | Load the editor's file through the cloud's REPL, alone or with its requires/dependencies |
| Interrupt the Evaluations | Stop what the cloud's REPL tabs run |
| Clear Inline Results | Take away the results shown after code in VS Code's editors, as Esc does |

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
| 0.3.1 | Non-clojure files are counted as pages; Python, JavaScript, TypeScript, CSS, HTML, and shell read in depth |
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

| Known limit | Effect |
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
| An agent on a tour | Hears you while it waits in the background, as Claude Code does after its turn. One that can't wait hears you once you tell it to go on, in its own window |
| A tour of uncommitted changes | Lists no files outside the cloud, other than deleted ones, and none that were only moved. A new file can't be rejected, nor a deletion |
| A model of your own on a tour | Hears what you type on its cards, and learns what you picked with the next question |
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

## Building from source

The build calls the ClojureScript compiler directly and bundles with esbuild. It needs a JDK, the Clojure CLI, and Node.js 18 or newer.

```shell
npm install
clojure -M:build release            # dist/extension.js, dist/analysis-worker.js, dist/webview.js, and dist/wavescope.mjs
clojure -M:build test               # tests on Node
npx vsce package                    # codecloud-0.4.8.vsix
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

## License

MIT; see [LICENSE](LICENSE). The bundled fonts, Recursive and Nunito, are under the SIL Open Font License, and the tree-sitter runtime and its C and C++ grammars are under the MIT License, with notices in `media/fonts` and `grammars/LICENSE.txt`. wavescope-mcp and the libraries bundled with it, the MCP SDK, Ajv, and zod among them, are under the ISC, MIT, and BSD-3-Clause licenses, with notices in `dist/wavescope-LICENSES.txt`, which the build writes. pdf.js, which draws PDF windows, is under the Apache License 2.0, with its notice in `dist/pdfjs-LICENSE.txt`, and xterm.js and its fit addon, which draw shell tabs, are under the MIT License, with their notices in `dist/xterm-LICENSE.txt` and `dist/xterm-addon-fit-LICENSE.txt`, all of which the build copies.
