# Controls

Every key, click, and command of CodeCloud, and how to work with them. [README.md](../README.md) tells what CodeCloud is.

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
| `N`, `W`, `E` | A new file, the windows menu, and the next environment |
| `/`, `M`, `L`, `R`, `G`, `H`, `I`, `F`, `?` | Search, names only, hide the dependency lines, REPL, grid, auto-hide the toolbars, hide the inspector, follow an agent or stop, legend |
| `[` and `]` | Close the cloud up or open it out |
| The sky button | Click, or press `E`, for the next environment, or rest the pointer on it and pick one from the list |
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
| Ctrl+Alt+- and Ctrl+Alt+= (Cmd+Alt on macOS, Ctrl+Shift+Alt on Linux) | The same, also with `codecloud.useStandardZoomKeys` off |

Rest the pointer on a button at the top right, and it opens to show its name and its key.

![You can edit the source code in cloud mode!](../docs/ex/demo.png)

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

The windows menu also lists the files VS Code's tabs show. A click flies to a text file's page, opens an image, PDF, or notebook in a window, as its tab shows it, and shows any other file in VS Code.

A window faces the camera wherever it floats. A click on it lets the pointer through, so its page scrolls and its links, buttons, and fields work, until the pointer leaves it. Dragging its bar moves it, its buttons reload it, pin it to the grid, open it in VS Code or the browser, and close it, and a double-click flies to it. Each cloud remembers its windows and where they float.

**Pin to the grid**, in the right-click menu of a page or a window, fixes it to the screen in a cell of its own beside up to three others, as VS Code splits its editors. One fills the view, two share it in columns, a third stacks with the second on the right, and a fourth makes two rows of two. The REPL pane's pin button pins the REPL or terminal it shows in the same way.

A cell holds tabs, as an editor group does. **Pin as a tab beside**, in the same menu while the grid has room, adds the page or window to the cell clicked last, or to the last cell, and once the grid holds four cells, **Pin to the grid** puts it there as well. A click on a tab shows it, its × sends it back to the cloud or the REPL pane, and dragging it onto another cell moves it there. Its right-click menu also moves it to a cell of its own or beside another cell's tabs, and closes a REPL or terminal for good. Dragging the empty part of a cell's header onto another cell trades their places, dragging the gap between cells resizes them, the rows of each column on their own, and a double-click on the gap evens them out.

Each cell zooms on its own, from half the editor's size to three times it, by Ctrl+scroll over it, Cmd+scroll on macOS, or by the zoom control in its header. The control's − and + take a step, its slider moves through the range, a double-click on the slider sets the editor's size again, and a percent typed in its box sets that zoom. A definition previewed from a cell draws at the cell's zoom. A pinned page shows its code in one column at that zoom, the scroll wheel scrolls it, and a click on its code edits it as anywhere in the cloud. A pinned window works as it does in the cloud, laid out narrower and drawn larger as its cell zooms in, and a REPL or terminal takes the keyboard in its cell, its text growing with the zoom. A page's header opens its file in VS Code and a window's reloads it. `G`, or the toolbar's grid button, which counts what is pinned, shows and hides the grid, and each cloud remembers what its grid holds, each cell's zoom, and where its borders stand. **Auto-hide the toolbars**, in the Views pane, hides the toolbar, the cloud's name, and the timeline until the pointer reaches the top or bottom edge, as a taskbar hides, and the grid fills the whole view meanwhile.

## Models

A click on a part of a Blender scene marks the lines that made it, strongest the one that says most. A double-click brings that page up beside the part, where it can be edited. In turn, the pointer or the caret on a line lights up what the line made, and inside a function that only shapes something, such as the waves of a sea, whatever it shaped. The right-click menu of a part goes to each of its lines, builds the model again, and hides it, and so does its box in the Views pane. A hidden model costs nothing, and its program stops.

## Tours

The keys and clicks of a tour are in the table above. [TOURS.md](TOURS.md) tells how to go through one, talk on its cards, and ask an agent for one.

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

A REPL tab connects to the nREPL server whose port file, `.nrepl-port` or `.shadow-cljs/nrepl.port`, sits in the cloud's folder or a folder above it, as nREPL, Leiningen, nbb, shadow-cljs, and Calva's jack-in write them. Without one, type a port such as `7888`, or `host:7888`, and press Enter. The pane follows the page you clicked last, so code typed there runs in that page's namespace, and when the REPL has not loaded the namespace yet, its `ns` form goes first. The load button in the pane's header loads/evaluates the current file and its requires/dependencies within the cloud.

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

## Agents at work

An agent shows in the Coworkers pane the moment it connects, before it reads anything, so **Follow** takes it up from its first step, and a line under the cloud's name says which agent the camera follows. The pane counts the agents connected, as the toolbar's badge and the status bar do, and a mark of its own beside each agent shows how it stands. A ring with a check means connected and ready, with no task taken yet; a turning arc, at work, with what it said it does; a pause, connected and idle; an arrow, its connection dropped and coming back, which takes Claude Code a second or two; and a crossed ring, disconnected, for ten seconds before it leaves the list. Under each agent, the pane counts its subagents at work and those it created. An agent connecting again takes its own place, so it counts once.

Starting `claude`, `codex`, `opencode`, or `gemini` in a shell tab or in any of VS Code's terminals with shell integration makes the cloud follow that agent once it connects, and Claude Code connects as it starts, before any prompt, when CodeCloud started it or when the hub was registered for the folder it starts in. Claude Code keeps a registration at its local scope by exact folder, so a `claude` typed in a subfolder does not find it. When no agent connects within twenty seconds, the line says so and offers the ways to connect one, and the Coworkers pane lists one in a shell tab under **Not connected**, with **Connect it**. `F`, **CodeCloud: Follow an Agent**, or **Follow the next agent to connect** in the Coworkers pane follows the agent that connected last, or waits for the next, and `F` again or Esc stops.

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
| Connect an Agent | Connect an MCP client to the agent hub, also one that is running, copy its address or token, or replace the token |
| Start Claude Code in a Shell Tab | Open a shell tab in the cloud in front that starts Claude Code, and follow it once it connects |
| Review Changes as a Tour | Go through what changed since the last commit in the cloud in front, to accept or reject it |
| Follow an Agent | Follow the agent that connected last in the cloud in front, or the next to connect; `F` in the cloud |
| Choose a Model for Tours | Choose a model of your own to give tours, or add or remove a provider |
| Evaluate the Form at the Caret, Evaluate the Enclosing Form, Evaluate the Top-Level Form | Evaluate from VS Code's editor through the cloud's REPL |
| Evaluate the Enclosing Form up to the Caret, Evaluate the Top-Level Form up to the Caret, Evaluate the File up to the Caret | Evaluate up to the caret from VS Code's editor, closing the brackets open there |
| Load/Evaluate Current File, Load/Evaluate Current File and Its Requires/Dependencies | Load the editor's file through the cloud's REPL, alone or with its requires/dependencies |
| Interrupt the Evaluations | Stop what the cloud's REPL tabs run |
| Clear Inline Results | Take away the results shown after code in VS Code's editors, as Esc does |
