# Changelog

## 0.4.9, pre-alpha

### 0.4.9-4

BUGFIXES:
- What CodeCloud tells an agent of itself reaches it whole again. With the last
  version's request to keep experiments where you can watch, it grew longer than
  Claude Code takes, which cut off its end.
- An agent that you asked to listen on a tour is no longer told that you didn't
  once VS Code has been reloaded.
- A window opened before the cloud's pages have come, such as a web page, is
  flown to once it has its place beside them. The view went to an empty part of
  the sky.
- Esc closes the windows menu.

IMPROVEMENTS:
- `M` shows names only, which was `N`.
- A letter held down acts once.

FEATURES:
- `N` makes a new file, `W` opens the windows menu, and `E` goes to the next
  environment.
- **Agents always listen**, on a tour's first slide, sets
  `codecloud.agents.listenOnTours` for the tours that come after.

### 0.4.9-3

IMPROVEMENTS:
- An agent no longer waits for what you do on a tour it made unless you want it
  to, since a tour is often only for reading and each time an agent wakes, its
  model gets your whole conversation with it again. Tell it in your own words, or
  press **Ask it to listen** on a card. `codecloud.agents.listenOnTours` has
  agents always listen.
- A tour's card tells when the agent isn't listening. It said that the agent
  waits for you, or hears of it, whether or not it did.

FEATURES:
- Agents are asked to keep the tests and experiments they write in the workspace,
  where the cloud shows them, and to say where to look. Tell an agent if you would
  rather not watch, or turn off `codecloud.agents.showTests`.

### 0.4.9-2

BUGFIXES:
- A web page in a window of the cloud can no longer pass for CodeCloud itself. The
  cloud took messages from any page it showed, so one could put words on the
  screen, and might have run code in a connected REPL or started an agent. It now
  takes only those that come from VS Code.

### 0.4.9-1

BUGFIXES:
- An agent that waits for you on a tour wakes for what you click and type, and
  no longer for what it did itself, such as changing what a card proposes, making
  a mistake in the tour's file, or taking back its own change. Each time an agent
  wakes, its model gets your whole conversation with it again.
- What you type or click while the agent writes an answer on the same card
  reaches it as soon as it is done. It heard of that only after the next thing
  you did.
- The box to type in on a card is whole when a tour goes on at the slide where
  you left it. Its hint was cut off until you typed.
- DeepSeek can give tours while it thinks, which it does unless told not to. It
  refuses a request with tools that lacks the reasoning of its earlier replies,
  and CodeCloud didn't send that back. This holds through OpenRouter too.
- Changing to another model of your own begins a new conversation, since a
  provider can refuse replies that another one gave. The tour stays as it is.
- The boxes and lists of VS Code that CodeCloud opens, as for adding a model,
  have the keyboard. One that opened after another, or after the command palette,
  often lost it to the cloud, so what you typed went nowhere until you clicked it.
- Clojure files that declare the same namespace in different places, as in a
  project and its copy, or in notes that begin with an `ns` form, each have their
  own page. They were all on one, below each other, so a long file of notes could
  hide the namespace it was about. The file where Clojure would look for the
  namespace has the page with its name, and the others go by their paths. A
  require, a click on a name, and the REPL lead to the nearest of them. A `.clj`
  and a `.cljs` that make up one namespace still share a page, also when one is
  the client's and the other the server's.
- Saving a view under a name that the cloud file already has replaces that view.
  It wrote the name a second time, after which the file couldn't be read and
  every setting in it was ignored until you mended it by hand.
- A conversation with a model of your own goes on after a reply that failed or
  was cut off while the model called a tool. The provider refused every later
  question, since that call never got an answer or couldn't be read. A call that
  was cut off no longer runs without its input, and the model is told why.
- Nor does a reply of blank lines alone, as before a tool call, end a
  conversation with an Anthropic model. Anthropic refuses such text, so it is no
  longer sent back.
- `cloud_overview` finds a folder whose name begins with a dot, such as
  `.github`. Agents were told that no page lies there.
- An address that can't be read, asked of the server behind an HTML or Markdown
  window, gets an error back. It was an error in the extension itself.
- Closing a Markdown or notebook window while its page is still being drawn
  leaves nothing behind. The other Markdown windows stopped following your edits
  after that, until the cloud was opened again.
- A shell tab keeps every line of a program's output. One was lost when the
  output arrived in two parts that split its line end, as can happen on Windows
  and in a terminal.
- A page command with a `:window` shows that window again when you had hidden it.
  The camera flew to where nothing was to be seen.
- Closing a REPL's tab while it still evaluates takes the waiting result off the
  page. It went on waiting beside the line.
- Changes that a formatter makes at one place come in its order. They came the
  other way around.
- A shell script's functions are found after a here-string, as `cat <<< word`, and
  after a shift, as `((1 << bits))`. Both were read as the start of a here
  document, which took in the rest of the file.
- Code that a shell script hands to a program, as in `python3 -c` or `node -e`, is
  no longer taken for the name of a file it runs.
- A Python lambda's parameters with defaults, as `n` in `lambda n=2: n * n`, are no
  longer listed among what the file defines.
- A Clojure name that holds a quote, as `step'`, is read whole. Ctrl+click on it
  led to `step`.
- A commit that an amend or a rebase takes away while it shows is named by its
  hash. The caption read *, 57 years ago*.
- A pen or touch that the system takes over while it selects code ends the
  selecting. It went on with the next move of the pointer.
- A provider of models added after another of its name was removed gets a number
  that is free. Two could have the same.
- A press on a page with Ctrl or Alt that carries it nowhere leaves it in its
  folder's cloud. It counted as moved by hand.
- Enter takes the word that an input method offers, as for Japanese or Chinese,
  also in the REPL, the find bar, and the search. There it sent the line, went to
  the next match, or opened the page found.
- Choosing an environment by key leaves the keyboard on it and the list open, to
  try the next. The list closed.
- A Blender script that ends with `sys.exit()`, `sys.exit(0)`, or
  `sys.exit(main())` has its model. It counted as failed.
- With replace open on a tour's slide, clicks reach all of the code. The
  empty place for notices lay over its left part and took them.
- The REPL pane keeps its size and place once you have clicked in it. When you
  came back to the cloud from another tab of VS Code, it was at its smallest, in
  the corner, and over a tour's board its last lines lay below the window.
- A toolbar button is lit only while what it opens is open. One that was clicked
  kept the keyboard, so the next key drew a ring around it, and Views, Arrange,
  and Coworkers stayed lit for a filter, an arrangement, or an agent.
- An agent that runs in a shell tab without a connection shows on a tour's card
  and in the Coworkers pane. The card said *No agent is connected*, also while
  one answered in the tour's file.
- An agent started from the shell's history, with Tab, or by an alias in a shell
  tab is noticed, on Linux and macOS. Only a command typed in full was.

IMPROVEMENTS:
- CodeCloud speaks of the agent, whichever it is, with its name after it, as in
  *The agent (Codex) waits for you*. Lists and badges have the name alone.
- A model of your own hears what you click on a tour's cards, as other agents
  do. It learned of that only with the next thing you typed.
- Changed lines stand on their colored boxes only while the **Changes** layer is
  on, in a page's code and in its minimap, and the legend tells of the boxes only
  then. They showed whatever layers were on. A tour's slides show what a change
  adds and removes as before, and so do two versions of a page side by side.
- The README is shorter and tells more of what CodeCloud is. What it does, tours,
  and every key, click, and command are in files of their own, `FEATURES.md`,
  `TOURS.md`, and `CONTROLS.md` in the folder `features`.
- A toolbar button opens under the pointer to show its name and its key beside the
  icon. They showed in a box below it, after a moment.
- `CONTROLS.md` names the zoom keys that work also with
  `codecloud.useStandardZoomKeys` off.
- The find bar says *5,000+* when a file has more matches than it finds, and
  replaces, in one go. It said 5,000.

FEATURES:
- **Connect it** connects an agent that is already running in a shell tab. For
  Claude Code, CodeCloud registers the hub and puts `/reload-plugins` in its
  prompt, and your conversation goes on. **Connect an Agent** has ways for one
  that runs elsewhere, too.
- A tour's file can name the agent that gives it, as in `:agent "Codex"`.
- The cloud file can name a `:main-folder`, as in `:main-folder "app"`. When files
  in several places declare the same namespace, as in a project and its copy, the
  pages in that folder have the names. Without one, a file in a folder such as
  `src` comes before others, and then the one the fewest folders down.
- A file that git ignores has a namespace's name only when no other file declares
  it, so bringing one in from the **Ignored** list renames none of your pages.

Impl details:
- The time in the first line of a tour's answers file is when the person last picked or typed something, where it was when the file was written. There is none until they do, since the file may tell of the agent's mistakes before. Until then an agent waits with `until grep`, where it waited for the file. After that its command is as it was.
- A change taken back in an editor counts as the person's when VS Code gives an undo as its reason.
- Once there is an answers file, only `tour_view` gives that command. Another from `tour_answer` or `tour_cards` could leave two running, or miss what was typed while the agent wrote.
- `roster/agent-words` names an agent in a sentence.
- A reply's `:reasoning` is kept when it came as `reasoning_content`, or unsigned in OpenRouter's `reasoning_details`, and goes back as `reasoning_content`. Signed reasoning stays out as before, since it could only go back whole.
- A page draws its changes from the last commit's text. `shown/drawn-node` leaves that text out unless the Changes layer is on, so turning the layer on or off draws the changed pages again and no others.
- `prompts` opens a box once the cloud has answered `:host/catch-up`, up to two seconds, since the cloud takes the focus only when it gets to it. Of 34 boxes opened without that 11 lost the keyboard, and of 28 with it none did. A fixed wait of 250 ms still failed in 3 of 4 clouds just opened. `workbench.action.focusQuickOpen` is no way back: it gives the keyboard to a box's list.
- `clojure/link.cljc` gives each file its page, and leads its requirements and references to the pages they mean. Files for different platforms share a page across folders unless the folders where their paths part both declare another namespace for one platform, as a project and its copy do. A page's `:namespace` is the one its files declare, and its `:name` is its id. A file that starts with `in-ns` is on its namespace's page when it lies in that one's folder or below. Pages' `:refers` are pairs of a page and a name, since a path has slashes too.
- `links/keeping` is the part of `links/following` that keeps what an edit leaves alone, now for any language's link. An adapter's `:link` has the cloud file's settings as its third argument.
- The browser jobs wait until pages have stopped gliding, however slow the machine draws. Search brings its page closer without a flight, which the wait didn't know of, so `harness-cloud` could measure a page on its way.
- The guide tells agents what waking costs, to start the next wait in the same step as an answer, and to offer a new conversation for the tour when theirs is long.
- The stars' `smoothstep` has its edges in the order GLSL asks for. What the other order draws is up to the graphics card.
- `clojure-format` indents new lines in Clojure, so `new-line-indentation` has no way of its own for them anymore.
- `presence-state/unconnected` tells the agents in shell tabs that haven't reached the hub, which `agent-request/agents` lists after the connected ones. The host looks every two seconds which program is in front of a tab's shell while an agent runs there, and sends `:host/agent-ended` once it is the shell again. node-pty doesn't know that on Windows, so there an agent counts as running until its tab closes.
- **Connect it** registers the hub for the folder that the tab's shell is in, since Claude Code keeps a registration for one folder alone. Linux tells it in `/proc`. Elsewhere it is the folder the tab began in.
- A new reply or a new `:agent` in the file of an open tour, with no connected agent on it, says that an agent answers `:by-file?`. That lasts until the tour is left or the agent quits.
- The browser jobs look twice before they say that an element has no box. The Coworkers pane redraws every 15 seconds, and a job that measured it just then found nothing.

## 0.4.8, pre-alpha

### 0.4.8-hotfix2

BUGFIXES:
- Claude Code gets your request for a tour as its first message also when you
  register the hub first and then press **Start Claude Code Here**. It started
  without it.
- Closing the list of models without choosing one leaves the agent you ask as it
  was. The model was asked from then on.

### 0.4.8-hotfix

IMPROVEMENTS:
- The Assistant's pane is gone, and what it was good for is in the Tours pane.
  There you see which agents are connected, click the one to ask, connect
  another, or choose a model of your own by an API key or on your computer. The
  pane tells when that model is at work, stops it, and shows what it said last.
- **Ask a connected agent** takes the place of **Ask Claude Code** and
  **Ask the assistant**. With no agent connected it offers the ways to connect
  one, and Claude Code started from there gets your request as its first
  message.
- A model of your own shows in the cloud by its name, and begins a new
  conversation with each tour you ask it for.
- `H` auto-hides the toolbars, which `T` did, and `Q` does nothing. A command
  for the page in hand is run with Ctrl+Alt+R or from the page's menu, as
  before, but no longer with `C`.

FEATURES:
- Keys for the panes that had none: `T` for Tours, `C` for Coworkers, and `V`
  for Views. The legend and the buttons name them.

Impl details:
- `presentation.agent-request` lists whom to ask, a model of one's own among the agents, so nothing asks "whom" beside the agent itself.
- A conversation keeps its turns and what was said last. The entries that only the pane drew, and the links from an answer to places in the code, went with it.
- `:view/connect-agent` and `:host/start-agent` carry a `:prompt`.
- The command `codecloud.chooseAssistantModel` is titled **Choose a Model for Tours**. Its id, the setting `codecloud.assistant.cacheLifetime`, and the keys stored for providers stay as they were.

### 0.4.8-13

IMPROVEMENTS:
- A Blender scene whose script repeats a lot builds faster, the lighthouse by
  about a sixth, and what is made after much calculating names the right line.
  The lighthouse's sea named one five lines too early. This needs Python 3.12
  or later inside Blender, which Blender 5.1 brings, and so do some Linux
  distributions with older ones. Others build as before.
- Water and other smooth surfaces mirror the sky of the hour, orange along the
  crests at dusk and deep blue at night. They mirrored the sky of the day.

FEATURES:
- A slide can show the cloud itself, above its code or in its place: a model
  with some of its parts lit up, a page set apart with those it is tied to, or a
  folder. Drag to turn it, scroll to go nearer, and double-click to go back. The
  button in its corner goes to the same place in the cloud. A tour names it with
  `:view`.
- A tour goes on at the slide where it was left, also after VS Code was closed,
  and the Tours pane says which slide that is. One that was walked to its end
  begins at its start again, as does a review that is written anew.
- Agents hear how many lines each slide shows, and which slides are too long to
  read easily.

Impl details:
- A slide's view is the living cloud, drawn once more by a camera of its own into the slide's half of the board. It costs what the cloud costs, waits while a slide is typed in, and a slide without one costs nothing.
- What two faults of graphics cards need is made in `render.driver-faults` alone. In every browser job `drawing_watch.js` fails a view that sends the card either of them, and the new job `harness-graphics-card` finds the machine's card by itself and compares what it draws with software's.

### 0.4.8-12

BUGFIXES:
- The mouse's back and forward buttons, and Alt+Left and Alt+Right, go from
  slide to slide during a tour. They did nothing there.

FEATURES:
- Slides are on the same trail as the jumps between files. Back from a page
  that you went to from a slide is that slide, also after leaving the tour, and
  back from a tour's first slide is the cloud where you started it.
- A button at the end of a file's name on a slide goes to that file in the
  cloud, and so does a click on the name, which opened the file beside
  CodeCloud before.
- A right-click on a slide's code or a file's name has the menu that the page
  has in the cloud, with **Go to it in the cloud** first. **Open in the
  editor** there opens the file beside CodeCloud, at the line under the pointer.

Impl details:
- `with-tour-steps` in `presentation.navigation` compares the slide shown before and after each event, so every way of going to one is on the trail. A step to the slide just before or after on the trail goes along it, which keeps the trail short.
- Back to a tour that was left opens its file again, and with that turns **Let the agent write** off, as each opening does.

### 0.4.8-11

IMPROVEMENTS:
- After a save, only the pages that it changed are colored again. In a cloud of
  740 pages the view takes a save in about 83 ms, where it took 112.

FEATURES:
- The lighthouse comes with CodeCloud. **CodeCloud: Open the Lighthouse
  Example** in the command palette puts a copy in a folder you choose and opens
  its cloud, where the model starts by itself.
- A cloud file can name commands of its own for the right-click menu of every
  page, as `:commands`: a line for the shell, or a VS Code command, and the
  page it serves, if it does. They stand before those of the setting
  `codecloud.pageCommands`, which take the same shape.
- A new cloud file has `:models` and `:commands` in it, commented out, and so
  has the lighthouse's. Take the semicolons away to see how each works.

Impl details:
- The right-click menu hands over the command that it shows, not its place in a list, so commands from anywhere run the same way.
- The browser harness stands with the tests, in `test/codecloud/harness`, a file for each thing that it stands in for.
- The start of a session, a joined terminal's output, and the assistant's asking are small functions with names, where each was one long one.

### 0.4.8-10

BUGFIXES:
- A model is built again for data, a picture, or a module saved while a build
  runs, also when that build is the first to read the file. Such a save was
  missed, and so were later ones, until the script itself was saved.

IMPROVEMENTS:
- VS Code's other extensions wait far less while CodeCloud takes up a save.
  In a project of 800 files, a save keeps them waiting an eighth of a second
  for a file of a hundred lines, where it took over half a second, and a
  quarter for one of seven hundred. Now only what the save changes is worked
  out again.
- A step through the git history takes half as long.

Impl details:
- `steps` keeps the results of work that is done again after every edit. The build of a snapshot, from imports to pages, is made of such steps, and working tree and commits share one chain of them.
- A `.cljc` file without a reader conditional is read once, not once for each platform.

### 0.4.8-9

IMPROVEMENTS:
- A large cloud moves about twice as smoothly. On a cloud of 740 pages, a frame
  takes about half the time it did while the camera turns or the pointer moves
  over pages, and a key typed on a page a sixth less.
- Everything in the cloud comes to rest as soon as nobody can see it move, so
  a cloud left alone does less.
- The cloud of a folder with headers beside their sources keeps its shape as
  the camera turns.
- VS Code's other extensions wait about an eighth less while CodeCloud reads
  the project again after an edit.

Impl details:
- What the view keeps of a page is a record, copied once a frame. Folder clouds are drawn as instances of one square, and the shaders swing paired pages' clouds and edges around with the camera.
- `presentation.easing` holds the easing that the pages, the light, the spacing, and the models each had of their own.
- The `harness-cloud` job waits until rest lasts. It could count what was drawn during the end of a fade, and fail.

### 0.4.8-8

BUGFIXES:
- A model comes back when VS Code's window is reloaded. Now and then CodeCloud
  said that it knew no program for it.
- Names of code within a card's words, or an agent's, are as readable as the
  words by night. VS Code gave them a dim gray.
- An added or removed definition is marked as a whole wherever changes show.
  The mark could begin with the end of the one before it and leave out its own.
- What was picked on a card is dropped when an agent changes its offer while
  the tour is closed, as it is while the tour is open.
- **Ask for a tour of this** leaves out a last line that the selection only
  reaches the start of.

IMPROVEMENTS:
- A change that is in the files already can be decided on a tour. **Reject**
  puts the old code back, **Undo** brings the new code back, and the slide
  shows both from the start.
- `tour_cards` alters a card of the same title, and leaves alone what the agent
  doesn't mention. It replaced the whole card.
- A slide of a change in very many files shows the first twelve, and says how
  many more there are.

FEATURES:
- Review what has changed since the last commit as a tour, with a button in
  the Tours pane, **Review its changes** in the menu of a page or a folder, or
  **CodeCloud: Review Changes as a Tour** in the command palette. It is made
  only when asked for.
- In a review, a change made alike in many places, such as a new name, is one
  slide, accepted or rejected once. Asked for again, slides whose change is
  the same keep your answers. The last slide names deleted files.
- **Add to a tour** in the menu of a page puts it, or the lines selected on it,
  on a slide of a tour you choose, or of a new one.
- Agents get the tool `tour_changes`, which makes such a review. On any slide
  they can show what they have changed by naming the place, without quoting
  the old code.

Impl details:
- `codecloud.model.uncommitted` makes the cards from the snapshot's `:base-text`, by definition, by file, or by folder, whichever gives at most 24.
- A change has two sides. `change/bring` gives the files either one, and `tour/decision` tells which side a pick stands for. `:was-made?` in the answers file says that the files had the change before.
- `line-changes/hunks` tells the lines that differ, and moves a block that could begin at several lines to where it reads best.
- `:gone-files` in the snapshot of the working tree names the files that the last commit has and the folder doesn't.
- A tool's effects hold `:writes`, a text by path, in place of a single `:write`.
- New jobs: `harness-review` and `vscode-review`.

### 0.4.8-7

BUGFIXES:
- Escape closes the Tours pane, as it does the others.
- The legend's words run into a second line. They ran past its edge.

IMPROVEMENTS:
- Tours has the Assistant's place in the toolbar and in the dock. The
  Assistant opens with `Q`, or with **Ask the assistant** in the Coworkers
  pane, as one of the ways to reach an agent.
- Enter in the Tours pane asks for the tour, and Shift+Enter starts a line, as
  in the other boxes.
- A slide at rest is drawn four times a second in place of sixty, and only as
  much of the sky as shows around the board.
- The sky turns from day to night smoothly in a large cloud at rest, too.
- `codecloud.toolbarColors` names `tours`.

Impl details:
- Tours use the same parts as the rest of CodeCloud, and new ones they needed are there for all: the dock's panes (`presentation.panes`, `hud.dock`), one box to type in (`hud.compose`), asking an agent for something (`presentation.agent-request`), places and edits in a text (`model.source`), and buttons with only an icon (`icons/button`).
- `:open-panes` in the state holds which panes are open, in place of five flags.
- `dom/rebuild!` keeps the focus and the scroll of a pane that is built anew.
- `common/soon-in-turn!` runs a step in turn with the edits once things rest.
- The browser tests share `dom/text-becomes!`, `dom/press!`, and `dom/type!`.

### 0.4.8-6

BUGFIXES:
- A card whose `:kind` is no word is told as a mistake with its line. The
  board stopped drawing.
- Notices during a tour stand over the code. They covered the first slide's
  Begin button.
- An agent that asks where you are during a tour hears of the tour, and not of
  the cloud behind the board.
- The numbers on a card's buttons are readable in VS Code by night. The 2 on
  **Modify** was light gray on yellow.

IMPROVEMENTS:
- The invitation to a tour names the agent it is from, and starting it follows
  that agent.
- A tour stays at the card it was at when its slides move.
- CodeCloud's assistant counts as connected until its cloud closes. It left
  after ten quiet minutes.
- VS Code keeps the code of a cloud's view in half the memory, about 6 MB less
  for each cloud.

FEATURES:
- You can talk on a tour's cards with the agent that gives the tour. The card
  tells who hears you, and whether they wait for you, are at work, or have
  left. An answer on another slide is told on the one you are on.
- Ask for a tour in the Tours pane, or with **Ask for a tour of this** in the
  menu of a page, a folder, or selected code. The agent you follow gets the
  request, or Claude Code starts with it in a shell tab.
- Agents get four tools: `tour_guide`, `tour_view`, `tour_cards`, and
  `tour_answer`. Slides that don't fit the code are refused, with the reason.
- An agent in any terminal can do the same through two files, without a
  connection. The answers file tells what you picked and typed, and what is
  wrong with a slide.
- Sketches: cards that show an idea and touch no file until you accept them.
- **Let the agent write**, on the first slide, has the agent's new changes made
  at once, each to be undone. It starts off with each tour.
- A change that an agent makes to a tour's code by itself is told as one from
  outside the tour.
- The assistant's models can give tours too.

Impl details:
- `codecloud.model.tour-writing` changes a tour's file as text, so what a person wrote and spaced in it stays.
- `codecloud.presentation.tour-agent` tells who is on a tour, and where a request goes. Control characters are taken out of a request, since a file's name can hold them and the request is typed into a shell.
- `codecloud.presentation.slide-code` finds what a card names in the files, apart from `slide`, which lays it out. The hub's tools check slides with it, so VS Code doesn't load the cloud's layout, layers, and highlighting for that.
- The first line of an answers file says when it was written. `tour_view` and the guide give a command that ends once that has changed, which wakes Claude Code after its turn.
- What the hub does for a tour happens in turn with what you do on it, so nothing is lost when both come at once.
- New jobs: `harness-tour-talk`, `vscode-tour-agent`, in which the job is the agent, and `vscode-assistant`, with a model of its own.

### 0.4.8-5

IMPROVEMENTS:
- The browser job that types on a slide passes on a slow machine too. It read
  the slide before a change was drawn, and the harness answered with choices
  from before the last key.
- The tests of reading commits wait for the reads to end, not for a set time,
  and pass on a busy machine too.

FEATURES:
- 3D models stand in the cloud itself, in front of the sky and among the
  pages. `:models` in the cloud file names glTF files, and Python scripts that
  build a scene in Blender.
- A save of the code, or of a picture or data it reads, builds the model
  again, in about a second for the lighthouse. The old one stands until the
  new one is ready, and stays when the code has a mistake, which is told and
  marked on its line.
- A click on a part of a Blender scene marks the lines that made it, and a
  double-click brings that page up beside it. The pointer or the caret on a
  line lights up what the line made.
- A model is as large as its cloud calls for, or as `:scale` says.
- Models can move. Their light, shadows, and reflections follow the sky's
  time of day.
- A model can stand around the whole cloud, as a landscape of your own.
- Any program can make models: `:run` in the cloud file names it, and
  `runners/README.md` says what it has to do.
- The lighthouse is an example, in `examples/lighthouse-scene/blender`.
- `codecloud.blenderPath` says where Blender is, when CodeCloud doesn't find
  it by itself.

Impl details:
- `codecloud.render.models` draws models after the sky and before the pages, into the same depth, with a scene and light of their own. Pages, lines, and folder clouds are now hidden by what is before them.
- Models give way as pages do: near the eye, and before a page being read. They dissolve pixel by pixel, so nothing needs sorting.
- `codecloud.io.workshop` keeps a maker's program open between builds, and `codecloud.model.makers` lists the makers. VS Code asks before the first run of each command.
- A model is loaded in meters, and `seats` in `codecloud.presentation.models` gives it a place and a size, which grows in steps with the cloud.
- Parts of more than 50,000 triangles, and the ground, are asked for at a click and not as the pointer moves.
- `runners/blender.py` follows the script with `sys.settrace` to note which lines made each object, and stops following code that only calculates.
- Shadows are kept in a texture with a stencil. VMware's virtual graphics card crashes on the ones three.js makes by itself.

### 0.4.8-4

BUGFIXES:
- Pages near enough to read keep their colors on VMware's virtual graphics
  card, which VirtualBox uses too. Some of them turned blue, green, magenta,
  or white, with round corners or thick edges.
- The cloud comes back by itself after a crash of the graphics, which any page
  in VS Code's window can cause for all of them. It stayed white, with a sad
  face in the corner. After two crashes VS Code refuses to draw for about two
  minutes, and a notice says so.
- A cloud opened during those two minutes says why it waits, and then opens.
  It stayed empty.
IMPROVEMENTS:
- The guide to the browser jobs says what drawing in software can't show, and
  when to use `--gpu`.
- The browser job that types on a slide passes on a graphics card too. It
  looked for hidden lines before the slide showed the rejection.
Impl details:
- `outlive-crashes!` in `codecloud.render.app` asks the browser for the lost drawing every three seconds, since the browser stops trying after a second crash. The text is drawn again too: a crash empties the canvases it was drawn on.
- `app/start!` now calls back with the app map, once there is something to draw on.
- On that card, attributes that are read from one shared buffer go wrong when the buffer holds a single instance. A run of pages now has room for two from the start.

### 0.4.8-3

BUGFIXES:
- The names that light up while Ctrl is held are as sharp as the code around
  them again. Since 0.4.8-1 they were drawn as if far away.
- A slide shows its code while the cloud shows names only, where it used to
  show only the names of its files.
- The assistant's model picker, and the one that connects an agent, stay open
  when VS Code gives the focus back to the cloud just after they open, which
  used to close them now and then. Esc closes them, and a click elsewhere no
  longer does.
IMPROVEMENTS:
- Modify puts the caret in the change on the slide, where it used to open the
  file beside CodeCloud. A click on a file's name still opens it there.
- A change in a long file is found about four times faster, on slides and in
  the Changes layer.
- Typing in a long file waits less at every key, in the cloud too, since the
  nesting of its brackets is counted several times faster.
- Esc on a slide stops typing first, and leaves the tour when pressed again.
FEATURES:
- The code on a tour's slide can be typed in, with the caret, selection,
  undo, find, and evaluation of the cloud. It is saved on leaving the slide.
- Typing in the lines that a change proposes makes the change first, as Modify
  does. Undoing it all leaves the card open again.
- A part of a file grows as you type in it, and opens where the caret comes to
  lines that were left out. A click on the ⋯ between two parts shows them too.
- Ctrl+click on a name shows its definition on the slide, with a Back button.
- Templates: a tour can name what several of its cards share, such as their
  kind and buttons. The card that proposes a change and the one that only
  informs are templates too, which a tour can replace.
- A card without a change has a Next button.
Impl details:
- `codecloud.presentation.kept-parts` moves the parts a slide shows along with the text, and `codecloud.presentation.proposal` has the text a change proposes, until the first key makes it.
- `codecloud.render.board-gestures` has the pointer and keyboard of a slide. Caret, find, lit names, and results are drawn by the same code as in the cloud, on the board's page layer.
- The view makes the change at once and tells the host which text it shows, so an answer that comes later takes back no key typed since.
- The hidden cloud isn't laid out again until the tour ends.

### 0.4.8-2

FEATURES:
- A tour can propose changes. The slide shows the old lines in red and the new
  ones in green, and Accept, Modify, or Reject answers it. Modify opens the
  file at the change.
- A change names the words it replaces, which have to be in the file once. It
  is made in every place it names or in none, and a slide whose change doesn't
  fit the code says why.
- A changed file is saved when you leave the slide, unless it had unsaved
  changes of yours before. Undo on the card, or Ctrl+Z in VS Code, takes the
  change back.
- A card can have choices of its own: another change, shown before it is made,
  another slide to go to, or an answer that is only noted down. The number
  keys press them.
- The first slide marks each card as open, accepted, changed, or rejected, and
  can accept or undo several at once, or all of a kind.
- What you pick is written to a file beside the tour, ending in
  `.answers.edn`, which an agent can read. A tour you only look at writes
  nothing.
Impl details:
- `codecloud.model.change` finds a change by its words, and takes it back wherever it has moved to. `codecloud.presentation.choices` has the buttons and marks, and `codecloud.vscode.session.choice-messages` makes the changes, all of a card's in one `WorkspaceEdit`.
- The view sends only the titles and what was picked. The host looks up the change in the tour it read itself.
- Slides show files the cloud leaves out.

### 0.4.8-1

IMPROVEMENTS:
- The edge of a page's header is as sharp up close as the rest of the page.
FEATURES:
- Tours: slideshows of the code on a whiteboard in the place of the cloud, a
  blackboard by night. Each slide has its code on the left, scaled to fit and
  drawn as crisply as in an editor, and a card about it on the right.
- A slide shows parts of a file, or of several, and leaves out what lies
  between them. A part is named by its definition, by words in it, or by
  lines, and the lines the card is about get a tint.
- The first slide shows all the others small. The arrow keys walk through
  them, Home goes back to the first, Up and Down go to other tours, and Esc
  leaves for the cloud, which is as you left it.
- The bar between code and card can be dragged to give either more room.
- A tour is one file ending in `.tour.edn`, so any agent that can write a file
  can write one. When a new one appears, CodeCloud asks whether to start it,
  in the cloud, or in VS Code while no cloud is in view.
- While a tour is open, the board follows its file as it is saved, and names
  the line of a mistake in it.
- A Tours pane lists the tours in the cloud's folder and makes new ones.
- `tours/` has a tour of how CodeCloud works, and a guide to writing one.
Impl details:
- `codecloud.model.tour` reads the file and `codecloud.model.excerpt` finds the parts. `codecloud.presentation.slide` makes a page of each piece of code, and `codecloud.presentation.tour-state` has the slides, the tours found, and the invitation.
- `codecloud.render.board` has a scene, a still camera, and a page layer of its own, made for the first tour. The stylesheet says where everything on the board goes, and the drawing reads it from there. The cloud isn't drawn while the board stands in its place.
- Pages drawn with `:still?` have their text at exactly its size on screen, in place of one of six sizes.
- The search and the watcher that find `.cld` files find tours too.

## 0.4.7, pre-alpha

### 0.4.7-10

BUGFIXES:
- A commit shows the first time you choose it. The cloud used to stay as it was
  until you chose the same commit again, so playing the history never moved
  and the arrow keys seemed dead.
- Stepping quickly no longer falls behind. Each press used to start another
  full read. Now one commit is read at a time, those passed over are skipped,
  and the one likely next is read ahead.
- A click between two ticks of the history bar shows the nearest commit, where
  it used to do nothing.
- The arrow keys, Space, and the cloud's other keys work after you tick a
  checkbox in the Arrange or Views pane, where they used to do nothing until
  you clicked the sky.
- A commit that cannot be read leaves what shows, where it used to leave the
  history waiting for good.
- Opening a file in the editor from an earlier commit opens it as it was then,
  read-only, where it used to open the file as it is now without saying so.
- The first step into history no longer reads every file again where Git
  checks files out with Windows line endings, as Git for Windows does by
  default. For this repository that is 0.7 seconds, down from 7.
- A commit being read while the cloud's settings change is read again with the
  new ones.
IMPROVEMENTS:
- A click on the code of an earlier commit says that history is read-only.
- The commit chosen pulses on the history bar while it is read.
- A step through history takes about half the work it did. The cloud is sent
  only what changed since the commit before, where it used to be sent every
  page, and pages whose files are the same keep their shape.
- Commits kept in memory share the pages they have in common.
- Coloring pages by folder and by dependents is quicker.
FEATURES:
- Ctrl-click, or Cmd-click on macOS, on a name in an earlier commit flies to
  its definition as it is now. Alt+Left returns to the commit. A definition
  that moved is offered on the pages that may have it, and one that no page
  shown has now shows where it was.
- Ctrl+Shift+D, or Cmd+Shift+D on macOS, over a page of an earlier commit puts
  the code now beside it, in the cloud and in the grid, and the arrow keys
  change which commit is on the left.
Impl details:
- `:host/snapshot-patch` carries any snapshot as its difference from one the view holds, page by page and part by part. The host and the view each keep the last commit and the last working tree sent, as `:held-snapshots`.
- `codecloud.io.commit-reads` reads commits one at a time for a viewer. The view names the next one as `:next-id` in `:view/select-snapshot`, and `:host/snapshot-unread` answers for one that could not be read.
- Places on the jump trail have a `:snapshot-id`.
- The first choice of a commit was lost because a promise ignores a bare keyword given as its step. `task/then` and `task/recover` now accept one.
- `files/content-key` takes CRLF as LF, as Git does when it stores a file. A file that Git stores with CRLF has another key than its blob, so a commit reads that file once more.

### 0.4.7-9

IMPROVEMENTS:
- The committed text under Ctrl+Shift comes up sooner on long files with many
  changes.
FEATURES:
- Ctrl+Shift+D, or Cmd+Shift+D on macOS, over a changed page with the
  **Changes** layer on keeps the last commit beside it until you press it
  again. Each column of old code stands left of its column of new code, a line
  on the same row in both, and gray marks the rows one side lacks. It works in
  the cloud, on a page brought closer, and in the grid, and follows the file
  as it changes.
Impl details:
- A page side by side is drawn once, as an ordinary page with twice the columns, and kept until either version changes. With none, a frame does no more than before.
- The line diff numbers the lines of both versions once and compares numbers instead of text.

### 0.4.7-8

BUGFIXES:
- Search opens above an open pane, where it used to open behind it, and its
  count of matches has a background, so it reads over whatever is under it.
- While the toolbars auto-hide, the toolbar's menus of environments and
  windows open above an open pane, where they used to open behind it.
FEATURES:
- Every section of the Views pane but **Folders** closes from its heading, as
  **Ignored** did, and one you close stays closed in every cloud.
  **Everything** and the views you saved have a heading, **Saved views**.
- **Flip the UI to the left**, a switch under **HUD appearance** in the Views
  pane, beside the one for the dependency lines, puts the toolbar, search, and
  the dock of panes on the left, and the cloud's name, the legend, and the
  REPL on the right. Each side opens at its default places and sizes until you
  change them, then keeps its own. The cloud stays where it is.
Impl details:
- `switches/views-sections` holds the sections that close, each a switch like any other.
- The right side keeps the `dock` and `repl-geometry` it had, and the left has `left-dock` and `left-repl-geometry`, so a layout from an earlier version is still there.
- Framing and the grid go by the part of the view beside the dock, on whichever side that is.

### 0.4.7-7

BUGFIXES:
- Java pages color words such as `record`, `sealed`, `yield`, and `when` as
  words of the language only where they are, so a variable named `record`
  reads as a name. `@interface` declares a type, and names with accents or
  dollar signs are read whole.
- Ctrl-click on a Rust name imported from a module written inside a file goes
  to that module's.
- An agent asking for the uses of a member, as `Packet::widen`, is told of
  those in files that never write the name in full, and a definition under an
  attribute no longer counts its own line.
IMPROVEMENTS:
- Holding the inspect key over a name, and listing a definition's uses, no
  longer slow down in files of thousands of lines.
- A Clojure namespace that imports many Java classes finds them sooner.
- C# has its color, cyan, for when it is read in depth.
FEATURES:
- Java is read in depth. A page lists its classes, interfaces, enums, records,
  annotations, methods, constructors, fields, and tests, tells which are
  private, and says what its file is for from the Javadoc of its first type.
  Lines, counts, lists of uses, and Ctrl-click follow each name as the
  compiler does: to the types around it, by imports, through the package, to
  inherited members, and on through what a field holds or a method returns.
- Java pages can be edited in the cloud, as those of every language read in
  depth can.
- Java has a color of its own on the Language layer, magenta.
- The Backrooms example comes in Java, with records, sealed types, patterns,
  and text blocks.
Impl details:
- `languages/java` reads tokens, and never needs a JDK or a language server. Held against `javac` over Gson, JavaPoet, and Spring PetClinic, it finds all 6,085 definitions, of which 41 fields go by the method of their name, 1,415 of 1,418 pairs of files where one uses the other, and 96 in 100 uses. Those missing are mostly fields being set, left out by design, and calls on values whose type only the compiler works out.
- Reading Java costs less than Rust for each line, and after an edit the 214 files of Gson are linked again in 4 ms.
- `languages/links.cljc` holds what the links of Rust and Java share, and `structure.cljc` the walk over brackets that began in Rust's reader.
- `names/name-at` reads only the name under the pointer, and `names/names-on-lines` a page's names in one pass.
- `:doc-rules` can say what may stand above a file's first comment, and that the comment on its first definition describes the file.
- An import with `:own-names?` says where names lead within its own file, as members that a nested type inherits do.
- Kotlin stands in for Java in the tests of languages read only as text.
- `language-adapters` builds and runs the Java example where Java 21 or later has its compiler, `polyglot` holds a small Java program, and `harness-definitions` clicks a method in it that its class inherits.

### 0.4.7-6

IMPROVEMENTS:
- The source is a tenth shorter and does what it did.
FEATURES:
- The lines between pages can be hidden, by a switch under **HUD appearance**
  in the Views pane or with `L`. Every cloud remembers it. Pages stay where
  they are, and a large cloud has less to draw.
Impl details:
- Docstrings are plain and short, 25,000 words where there were 69,000. A function whose name and arguments say enough has none.
- A panel, a layer, or the analyzer keeps its state in one atom holding a map, about 130 atoms where there were 219. What can be worked out from another value is no longer kept.
- The on/off preferences are one table in `codecloud.presentation.switches`, and one event, `[:toggle switch]`, flips any of them.
- Functions, arities, and fields that nothing used are gone, 110 functions used only in their own file are private, and helpers that several files wrote out live in one.

### 0.4.7-5

IMPROVEMENTS:
- A folder shows about a fifth sooner, and reading it takes less memory. The
  crates of clap took 8.5 seconds where they took 11.
- A shell script is tied to the files it runs with `ash`, `luajit`, and
  `kotlin` too, and to those of any language added later.
- Adding a language takes one folder and a line in each of two lists, and
  `src/codecloud/languages/README.md` shows how, with a small language
  written out whole.
Impl details:
- The threads that read files run a script compiled with `:advanced`, 1.0 MB where it was 3.0. It gives the same facts, byte for byte, for 2,260 files. The rest of the extension is compiled as before.
- `languages/<language>/look.cljc` holds how a language's files are known and how its pages look, `read.cljc` its reader and its adapter, `resolve.cljc` where its imports lead, `link.cljc` the one step its files take together, and `names.cljc` how it writes names. The view still loads the looks alone.
- An adapter is a map of `:read`, `:link`, `:manifests`, `:index`, and `:resolvers`. `codecloud.model.resolution` no longer knows any language's rules of import, and what a language's resolvers need of the whole cloud is worked out only when one of its imports asks.
- The colors of the Language layer, indentation, the advice on import loops, theme scopes, VS Code's ids, and the grammars of tree-sitter are read from the looks, where nine files each had a table of languages.
- The extensions that VS Code's menus list in `package.json` are held against the catalog by a test.

### 0.4.7-4

BUGFIXES:
- Rust pages color comments within comments, raw, byte, and C strings,
  characters such as `'"'` beside lifetimes, and numbers beside dots, as
  `0..10`, as Rust reads them. A quote or a bracket in one of them could
  color the code after it as text.
- An HTML page with an attribute that has no value, as in `<a rel>`, is read,
  where it had shown that it could not be analyzed.
- A name that an R test assigns inside its block stays there whatever the
  function that tests is called, as `tar_test`, where only `test_that`'s had.
IMPROVEMENTS:
- A new Rust file indents by four spaces.
- An R pipeline of the targets package is drawn with the scripts that its
  `tar_source()` loads.
FEATURES:
- Rust is read in depth. A page lists its functions, methods, structs, enums,
  unions, traits, type aliases, constants, statics, macros, and tests, tells
  which are private, and says what its file is for from its `//!` comment.
  Lines, counts, lists of uses, and Ctrl-click follow `mod`, `use`, and the
  paths written in the code, such as `crate::level::draw()`, as the compiler
  does: through modules in files, folders, and braces, names passed on by
  `pub use` or a `*`, `#[path]`, macros, type aliases, and the crates of a
  workspace with the names their `Cargo.toml` gives them. A module with a
  file for each platform leads to all of them.
- Rust has a color of its own on the Language layer, a rust brown.
- The Backrooms example comes in Rust, as a library with two programs and
  tests.
Impl details:
- `languages.rust` reads statements from tokens, and never needs `cargo` or a language server. Held against the `syn` parser over the 1,123 files of 14 published crates, all 21,716 definitions agree in name, kind, lines, and visibility, but for 14 methods on types without a name, such as `[T]`, which go by their trait. It lists about 950 more, inside macro calls that `syn` cannot look into.
- `languages.rust-modules` builds each crate's tree of modules and follows paths through it. Of the 9,120 uses rust-analyzer finds in ripgrep it finds 9,098, of 13,419 in clap 13,227, and of 4,800 in serde 4,702. The rest are mostly reached through a trait or a type parameter, or are locals that rust-analyzer lists under the name of a definition. It counts more besides, within macros such as `assert_eq!` and in code that a crate's default features leave out.
- A Rust file that no `mod` declares belongs to the module of its folder, unless Cargo builds it as a program or a test. `automod::dir!` declares files that way.
- Held against R 4.3.3 over ten CRAN packages, R's reader agrees on all 12,797 top-level forms, and on 5,823 of the 5,826 uses between files that `codetools` finds.
- An adapter's `with-modules` turns written paths into imports whose resolver, `:known-file`, takes the file as given.
- After an edit within a function, only that file's paths are followed again. For the 502 files of tokio that takes 2 ms in Node where following every path takes about 500, as a changed name, `use`, `mod`, or `impl` still does.
- Rust costs 31 to 33 ms per 1,000 lines on the JVM, where Clojure costs 29 on the same machine, and slightly less than Clojure in the extension.
- `Cargo.toml` is read as a manifest, for the names of its package, library, and renamed dependencies, and for its edition.
- Words such as `await` weigh as concurrency after a dot too, as in `read().await`.
- `language-adapters` builds and runs the example where Rust 1.66 or later is installed.
- The `polyglot` fixture holds a small crate, and `harness-definitions` clicks a method in it that its library only passes on.

### 0.4.7-3

BUGFIXES:
- R pages color raw strings, such as `r"(C:\dir)"`, names with accents, and
  members named by reserved words as R reads them. A raw string holding a
  quote or a bracket colored the code after it as text.
- Ctrl-click follows a name written without a letter, such as R's `%||%` or
  a Clojure function named `<+>`, as its preview already did.
FEATURES:
- R is read in depth. A page lists its functions, values, and operators, its
  S4 generics and methods, and its S4, R6, S7, ggproto, and reference
  classes with their members, and counts the uses of all but members, as in
  Python and JavaScript. Lines, counts, and Ctrl-click follow `source`, a
  folder of scripts listed and sourced, `library` of a package in the cloud,
  and `pkg::name`. The files of a package see one another's names, its tests
  see those and what their helper files define, and a Shiny app sees the
  scripts of its `R` folder, all without a word in the code to say so, as in
  R.
- R has a color of its own on the Language layer, a steel blue.
- The Backrooms example comes in R, as a package with two scripts and tests.
Impl details:
- `languages.r` reads statements by R's own rule, that a line's end ends one unless a bracket, an operator, or a header leaves it open. Held against R 4.3's parser over 1,300 files of eight open source projects, all 714,516 tokens agree, the last line of all 3,042 functions does, and the names files define at the top level do in all but seven files, which define operators such as `$<-`, or assign in a block R only quotes. Of the 19,843 names those functions take from outside, by `codetools`, it misses one and adds 135.
- Files share names through scopes. An adapter's `with-scopes` gives each file's facts `:shares-in` and `:sees`, and `resolution/with-shared-uses` adds a requirement of kind `:shared` for each file whose names it uses, past those an import brings. In seven R projects it finds every use of another file's function that `codetools` does, but for `:=`, an operator. Nothing in it is R's own, and Java's packages and C#'s namespaces can use it.
- An adapter may give `read-structured` its own `:joined-tokens` and `:chains-in`, for a lexer that reads operators whole and names that hold dots. `names/member-parts` and `member-named?` say how a language's members join to their owners.
- `DESCRIPTION` is read as a manifest, for the package's name.
- `names-in` hands each language's reader the tokens before and after one, where a reader searched the whole line for each. A style sheet with a line of 36,000 characters reads in 1 second where it took 15.
- R costs 24 to 58 ms per 1,000 lines on the JVM, by how dense they are, where Clojure costs 60, and as much as Clojure in the extension.
- `language-adapters` runs the example where R 4.1 or later is installed.
- The `polyglot` fixture holds a small R package, and `harness-definitions` clicks its `%||%`. The job's C++ click passed without a jump, since it clicked text too small to click into and `Board.cpp` was in view anyway. It lifts the page first now, and reads where the jump led from the jump trail.

### 0.4.7-2

BUGFIXES:
- Ctrl-click finds a name through the file's own imports in every language,
  then asks VS Code, and goes by the name alone only when neither knows it.
  Outside Clojure it went by the name alone, so a name could lead to a
  definition of the same name in a file never imported, or in another
  language. The preview under Ctrl looks in the same order.
- VS Code's language extensions answer on every page of code. A language
  CodeCloud reads with an adapter of its own, such as Clojure or Python, was
  never asked about, so it had no jumps into libraries or to locals, no
  hovers, and no lists of uses on Ctrl+Shift-click.
- A name defined inside an archive, such as `clojure.core/map` in its jar,
  opens in VS Code's editor.
- JavaScript and TypeScript files no longer lose the definitions below some
  lines. A closing tag, an apostrophe, a web address, or a slash in the text
  of a JSX element, and a regular expression with a slash between square
  brackets, could swallow the brackets after them. A template string that
  holds another, or a backtick among the words between tags, no longer does
  so either, and the code within `${ }` reads and colors as code.
- Shell pages keep the functions around a `case`, whose `)` ended them, and
  around arithmetic, nested `${ }`, `$'...'`, and words such as `while` among
  a command's arguments.
- C and C++ code that `#if 0` leaves out, or the `#else` of an `#if 1`, no
  longer counts as includes, definitions, or uses.
- A C or C++ header in another folder than its source finds it though other
  files share their name, by the folders the two have in common. One other
  `util.h` or `util.c` anywhere in the cloud left them apart, so a jump had
  to go through VS Code or a menu, and uses did not count toward the source.
IMPROVEMENTS:
- A large cloud draws faster. Its pages are drawn together, far to near,
  where each was a draw call of its own, and what each frame works out about
  pages, labels, dependency lines, and folder clouds costs a third less. A
  cloud of 600 pages seen from afar takes 3 draw calls where it took 602.
- Minimaps come with the cloud. The analysis works them out as it reads each
  file, so the view neither asks for the text of a page seen from afar nor
  reads it again. Pages being edited, showing changes, or in a language VS
  Code colors work theirs out from their text, as before.
- Code is read two to three times as fast in Clojure, Python, JavaScript,
  TypeScript, and C, and 1.3 to 2 times in the rest, both when a cloud is
  analyzed and when its pages are colored.
- What the analysis threads find, and every message between VS Code and the
  cloud, travels in a lighter form. The view reads this repository's cloud in
  43 ms where it took 1.5 seconds.
- A jump follows a name through scripts that only pass it on, as an index
  that re-exports a folder does, and a default import finds what the script
  calls its default.
- A jump that goes by the name alone looks only on the page and those it
  imports. A name defined only on other pages opens a menu that offers them,
  where it flew to the first.
FEATURES:
- Every language read in depth lists what its files define far more fully.
  JavaScript and TypeScript gain default and CommonJS exports, every name a
  declaration binds, and class fields that hold functions; Python every name a
  module or class assigns; shell scripts their variables; style sheets their
  custom properties, animations, classes, ids, and Sass and Less names; HTML
  its ids and what the scripts and styles inside it define.
- Ctrl-click, the preview under Ctrl, and the list of uses work on the names
  style sheets, HTML, and shell scripts write, as one class among several in
  `class="cell map"`, or `${SEED}` within a string.
- Pages of every language read in depth say what their file is for, as
  Clojure pages do, from a docstring, the comment at the top, or an HTML
  page's description.
Impl details:
- `render.page-bodies` draws every page's glass as instances of one square. A page's look is 28 numbers in an array of its own, which `draw-bodies!` copies, sorted far to near, into a run's buffer. A run ends at a page with text or marks over it, at a change of layer, as a grid cell's page has, and at the depth of each window. Page meshes stay, unseen, for the pointer to meet.
- `render.minimap` keeps every minimap in one texture of 1,904 texels a row, 112 rows of code to each, sending only the rows that changed. `presentation.table-rows` hands stretches of it out and joins them again. It grows to the tallest texture the graphics card takes; when that is full, pages off screen give theirs up.
- `languages.runs` works out a file's `:minimap-rows` in `analyze-file`, one character to a number. The first analysis of a cloud takes about half a second longer for it.
- `pages/settled?` tells the pages with nothing to build or fade, most of a cloud's at most frames, which skip `built-page`. `pages/placing` grows only when a page moves or fades in or out, so folder clouds are not written again as the camera turns.
- `codecloud.packed` writes messages as JSON with each keyword and each map's keys written once. `protocol-version` is 2. On the JVM they stay EDN.
- `languages.lexer` tries a lexicon's patterns as one regular expression and keeps its state between tokens in locals. Over 46,888 files, 7.1 million lines, it gives the same tokens as before.
- `facts` gains `:doc`, `:default-name`, and `:minimap-rows`, and `language-adapters` records each page's doc in its goldens. Classes and ids of a style sheet are left out of a page's count of definitions.
- `harness-frames` checks that at most 40 calls draw a cloud of 600 pages, and that the view highlights no file whose minimap the host worked out. Drawn in software, a frame of this repository's cloud took 58 ms of script while turning, where it took 87 before pages, labels, lines, and folder clouds were lightened.
- `graph/names-imported` keeps, for each page outside Clojure, `:imported-names`, from each name an import binds to its page and the name there, and `:imported-pages`, those that bring in all their names. An adapter marks such an import `:brings-all?`, as an `#include`, a C++ module import, a shell `source`, and a CSS `@import` do; a star import is one by its bind. `definitions/exact-choices` reads them.
- `inspection/written-name` reads the name under the pointer with what it is reached through, as `level.draw` or `Board::read`. A name reached through anything else, such as a call, keeps a leading joiner, so `.draw` is never taken for the page's own `draw`.
- `:jump-to-name` and `:preview-name` carry the name's place in its file and take the place of `:jump-through-editor`, `:editor-hover`, and `:end-editor-hover`. `editor-features/asked-about-name` asks for a definition, a hover, or uses, and never about a file type or an earlier commit. A preview's answer is dropped once the pointer has left the name.
- `:most-milliseconds` in a question bounds the host's answer, through `task/within`. A location in no file on disk carries its `:uri`, which `:view/open-location` opens.
- In a lexicon, a span may say what it `:fits?` on its line, that it `:must-close?` there, and the `:shelter` within which its close is an ordinary character. Compared over the 9,371 scripts in `node_modules`, 94 read differently: 21 gain 493 definitions, such as 345 in Playwright's test runner, and the names dropped were locals that had passed for definitions.
- The harness answers about names in Java, Python, and the languages its bundle declares, where it answered in all. The `features` fixture gains two Python pages, and `harness-asking` jumps from one through an import and through a value.

### 0.4.7

BUGFIXES:
- A cloud of hundreds of pages no longer lags while its pages fill in, or
  while many of them are close enough to read. Every frame highlighted the
  code of every page still waiting for its minimap, and of every readable
  page once more than 48 showed, over and over. Each page's code is now
  highlighted once, a few pages a frame, as the frame's time allows.
- Claude Code started from CodeCloud connects to the agent hub. It connected
  only where the hub was registered with Claude Code for that very folder,
  with the token it holds now, so a Claude Code started in the cloud's
  folder, after the token was replaced, or by a person who never registered
  the hub, did not connect, and there was nothing to follow. The start now
  gives Claude Code the hub, and the cloud follows it once it connects.
- **Claude Code** in the + menu, **Claude Code here** in Connect an Agent, and
  **CodeCloud: Start Claude Code in a Shell Tab** show the shell tab where
  Claude Code is at work, or on its way to connect, instead of opening
  another shell with another Claude Code, and follow it. A Claude Code
  connected from outside the cloud is followed, with a notice, and no shell
  opens. The + menu closes whichever way the click goes.
- Claude Code started through a command path with spaces, such as
  `C:\Program Files\nodejs\claude.cmd`, is followed once it connects. Its
  words hid the program from the cloud, so no start was reported.
FEATURES:
- **Most changes** in the Arrange pane places pages by how many uncommitted
  changes they hold, the most first. Each edited spot counts once,
  whether code was added, updated, removed, or replaced there, and pages
  with equally many go by the lines changed. A page's details say its place
  and its count.
Impl details:
- `pages/apply-page!` highlights a source only when its page needs rows and the frame has time, inside `page-text/building`, so highlighting counts against `:build-budget`. It ran before the budget was asked, for every page with a source, and the cache behind it holds 48, so more pages than that pushed each other out at every frame. `rows-current?` answers from the rows a page already holds, by the `:highlighting-key` they were made from. A page whose text the frame had no time to look at is marked `:text-behind?` and asks for another frame, so an edit never waits for the pointer to move.
- The new `harness-frames` job opens a generated cloud of 600 pages, turns it, and moves in until its pages can be read, checking that each file was highlighted once. It counts files, through the harness's `codecloudHighlighted`, and times nothing, so a busy machine cannot fail it. Without the fix it counts 849 to 3,110 highlightings of the 600 files.
- `line-changes/change-counts` takes the place of `changed-line-count` and gives a file's `:changes`, the hunks of its diff, beside its `:changed-lines`; both reach a page's metrics summed over its files. An arrangement may name a `:tie-breaker`, and `arrangement/ranked-ids` takes the arrangement's key in place of its metric. `harness-panes` picks Most changes over the harness's demo changes and checks the order on screen.
- `codecloud.agents.launch/agent-command` builds the command that starts Claude Code, quoting for PowerShell, the command interpreter, and POSIX shells, and ending in `--mcp-config` naming a file that `hub-config` describes. `codecloud.vscode.agents/claude-code-command!` writes that file, `claude-code-hub.json`, afresh at each start into the workspace's storage folder, or the extension's when no workspace is open, through `codecloud.io.files/write-private-text`, which sets its mode to the owner's alone, and removes it when the hub stops. Without a serving hub or a folder to write, Claude Code starts as before. Run against Claude Code 2.1.352, `--mcp-config` connects in a folder where the hub was never registered, and outranks a registration with a stale token, which fails with HTTP 401. That version keeps local registrations by exact folder, so one made for the first workspace folder does not reach a shell that starts in another folder, as a cloud's can, and hides header values in `claude mcp get`.
- `:host/agent-launched` carries `:tab`, the shell tab whose shell ran the command. The presence keeps `:tab-agents`, the agent each tab started, set when the agent that was awaited connects, and `presence-state/at-work` tells which Claude Code is at work or on its way. `codecloud.presentation.agents/start-claude-code` handles `:start-agent` and `:host/start-agent` in place of `repl-state`, and `repl-state/show-tab` shows a tab in the pane, or leaves a tab pinned in the grid to its cell. A launch that the host starts by name is reported by name.
- The stand-in for Claude Code in the e2e suite reads `--mcp-config` as Claude Code does. `vscode-shells` starts Claude Code with no registration, where it registered the hub first, which hid the fault, and checks the hub was never registered. `harness-repl` clicks Claude Code while it starts and again once it connected, a check that fails without the change.
- `harness-repl`, `harness-definitions`, `harness-asking`, and `harness-editing` no longer fail on a busy machine. Their helper waited for the camera to fly to the page searched for, but search lifts the page to the camera, so it gave up after three seconds and pointed at a page still on its way, too small to take a click. `harness/lift-page!` takes the place of `fly-to!` and waits until the page rests with its code readable, which the harness's `codecloudReadyToPointInto` tells.
- Unit tests cover the command in each shell, the hub's configuration, the file's mode, which tab started which agent, and the click in each state: nothing at work, starting, connected, gone, overdue, pinned, and from outside the cloud.
- `package-lock.json` moves the development packages under vsce and wavescope's MCP SDK past three advisories: `@azure/msal-node` to 7.2.5 and `@azure/identity` to 4.14.1 (high), and `cross-spawn` to 7.1.2 (critical, on Windows), with `semver` 7.8.6. None of them reaches the `.vsix`. vsce's `minimatch` keeps two moderate advisories until a vsce after 4.1.1 is released.
- Code nothing used is gone: `cloud-tools/presence-request`, `line-marks/views`, `placement/order` with the `:order` a ranked wall's layout request carried for it, `sessions/shown-in-grid?`, `terminal-view/focused?`, and the `:close-windows-menu` handler. So is code only tests called: `runner/run-question!`, `presence-state/place-location`, `source/line-count`, `mcp-stdio/list-tools!` and `running?`, and `c-family/grammar-text`, whose tests now see the grammar's text where analysis hands it to the parser. `ui-state/handle-all` moves to the test namespace `codecloud.presentation.event-runs`, and `config/source-path?` to `codecloud.fixtures`.
- Two tables nothing read now do the checking: `protocol/message` refuses a `:view/ask` whose `:intent` `protocol/intents` does not list, and `facts/contract` is the ordered list of facts that `facts/problems` checks, each with what it holds, whether an adapter may leave it out, and its test.

## 0.4.6, pre-alpha

### 0.4.6

BUGFIXES:
- The agent hub no longer accepts a `Host` or `Origin` naming a domain that
  begins with `127.`, such as `127.example.com`. The token was required
  throughout.
- A landmark search of a folder names its files from the workspace, so a
  result can be passed straight back to another tool.
IMPROVEMENTS:
- The JVM tests run in seconds instead of minutes.
- The agent hub tells agents to outline a long file with `page_details`.
FEATURES:
- A **Changes** color layer shades each page by its uncommitted diff, from
  charcoal gray for unchanged to bright green for the most changed. Turn it on
  under **Color by** in the Arrange panel. While on, it colors the pages by
  itself, and its two colors can be changed from the legend.
- Changed code stands on colored boxes, in a page's code and its minimap:
  green behind added lines, yellow behind changed ones with the changed
  characters deeper, and a thin red seam where lines were removed. They show
  whatever layers are on, and a light sky draws them stronger.
- Holding Ctrl+Shift, or Cmd+Shift on macOS, over a changed page while
  **Changes** is on shows the page as last committed: removed lines come back
  on red, changed lines show their old text on yellow, and added lines hide
  behind a thin green seam. The page keeps its width and grows or shrinks
  downward, and lets go when the keys come up. Uncheck **Ctrl+Shift hides new
  code**, under **Color by**, to keep each stretch's new lines after its old
  ones, marked `+`. The page being edited keeps its text.
Impl details:
- `codecloud.model.line-changes` compares each file with its text at the last commit by Myers' diff, splitting at lines found once on each side when two versions differ too much for one pass. A page's size of change counts a rewritten line once. Within each stretch the versions do not share, `line-diff` pairs the most alike lines as changed, by a dynamic program over how many pairs of neighboring characters they share, squared, and pairs none below 0.35, where edits measured 0.59 and up and unrelated lines 0.27 and down. `changed-spans` finds the characters between what two versions of a line share at each end.
- `codecloud.presentation.line-marks` lays out the rows of each view, as the file is now, as last committed, and as committed with the new lines kept, with seams where a view leaves lines out, and wrapped lines carry their marks onto each row. The minimap gives each line a 17th texel for its marks, which the page shader draws as the text fades, and the palette has a color for each kind on both skies.
- `codecloud.presentation.committed-view` picks the page the keys show and measures its committed text, and `scene/shaped-as-committed` sizes it on its own columns. A page shown as committed names no lines, so the inspect key, problem marks, results, and agents' highlights pass it by. The harness acts out changes in three orchard files with `changes=demo`.
- The analyzer asks git which files differ from the last commit, and the working tree's snapshot carries each changed page's `:changed-lines` metric and its changed files' committed text. The view compares the lines it shows with that text, so the boxes follow typing. A commit re-reads the working tree when VS Code's git extension sees `HEAD` move. A repository without a commit, and a folder outside one, show no changes.
- A layer marked `:alone?` mutes the others while on, and `heat-layer` takes `:from-zero?` and `:least-share`, so that one changed line already stands clear of an unchanged page.
- `layout.cljc` hints its arrays, which ends the reflection that took nearly all of the JVM tests' time, and layouts come out bit for bit the same. The JVM runner runs namespaces side by side, on virtual threads where the JDK has them. A namespace marked `^:serial` runs alone, as `catalog_test.cljc` must, and `--serial` runs them all one at a time.
- The REPL host's most deeply nested functions use `^:async` and `await`, with requests made of several messages going through `send-request!` as single ones do. The state that restyles pages is `scene/look-inputs`.
- Unit tests cover the line diff, the line marks, the committed view, the Changes layer, reading a repository's changes, loading files in the REPL, requests with no server, loopback addresses, and folder search paths.

## 0.4.5, pre-alpha

### 0.4.5

BUGFIXES: 
- Windows could fail to activate given a disparity between their layer, and
  the codecloud frame if the VSCode zoom level became too much larger (>150%)
- Views 'go-tos' (when you ctrl+click a file or folder to view it) now jump
  back and forth with the forward and back mouse buttons.
- Ctrl+Alt+H shows the whole cloud, as Home does.
- Fixed an issue where agent conversations were lost if the cloud needed
  to be reloaded.
- Previews keep their tab until VS Code closes.
- Tests cover each, with a stand-in OpenAI-compatible model in the
  vscode-basics job.  
Impl details:
- `test-resources/windows/long.html` gives the windows a page long enough to scroll. The `harness-windows` job checks that a click hands a window the pointer, that a held window lays its page out at the size it shows, that the wheel and a drag reach a page from another site in the cloud and in a grid cell, and that a flight to a window keeps the camera when a refit asked for before it comes due. The `vscode-windows` job opens a second VS Code drawn at 150%, through `codecloud.e2e.vscode`'s new `:scale`, and checks that a held window lays its page out at the size it shows and that the wheel and a drag reach its page, checks that fail without the change. Both jobs open the page through the cloud's address field, and `codecloud.e2e.dom` turns the wheel and drags for them.
- A file or folder jumped to via the Views Pane (using Ctrl+click or **Go to it in the cloud**), joins the trail of jumps as ctrl+clicking a definition does. Alt+Left or the mouse's back button returns to the view it left, and Alt+Right or the forward button goes to it again. Leaving a view on a page returns measured from that page, so it holds when the layout moves after the go-to, and a view left elsewhere returns as the camera stood.
- Unit tests cover the Views pane's jumps along the navigation trail and the steps back and forward from them. The `harness-panes` job checks that each file and folder gone to joins the trail and that the steps return to the views they left, and the `harness-cloud` job checks Ctrl+Alt+H. The `vscode-basics` job serves a stand-in OpenAI-compatible model, chooses it through the pickers, and checks that the conversation outlasts its cloud's tab and that a cloud opened from the explorer keeps its tab when another file opens after it, checks that fail without the changes. `codecloud.e2e.vscode` puts the text for the palette, quick open, and going to a line into the quick input's field directly, as its new `answer-input!` does for an input box, since keys typed at the window work the cloud's shortcuts whenever its webview takes the focus back, and gains `pick-choice!`, which `run-command!` now uses.

## 0.4.4, pre-alpha

### 0.4.4

- `test/example/language-adapters` holds an example for each language adapter, in Python, JavaScript, TypeScript, Clojure, Bash, C, C++, HTML, and CSS with SCSS, Sass, and Less. Each writes the same two programs about the Backrooms to the specification in `test/example/README.md`, `noclip`, which prints a level generated from a seed, and `escape`, which plays it with moves typed as letters, so one seed draws one level in every language. Each example reaches for as much of its language as a program this size can use, including text a reader can mistake for code, such as an import line inside a C++ raw string or a script tag inside an HTML comment. The C++ example also builds as a module with two partitions, and the HTML example plays in the browser.
- The `language-adapters` job runs every example whose toolchain the machine has, the Clojure one on both the JVM and nbb, and holds what each prints against ten reference runs in `test/e2e/goldens/noclip`. It checks that each refuses a bad option with status 2, plays the same escapes on the HTML page in Chromium, compiles the SCSS, Sass, and Less sheets to the same rules when `sass` and `lessc` are on the path, and holds the analyzer's reading of every example against a digest in `test/e2e/goldens/language-adapters`, which `--update-goldens` rewrites. On Windows, it links the C++ example with `-static`, since an older `libstdc++-6.dll` earlier on the PATH stops a program MinGW builds from starting, and a check that fails names the exit status as Windows writes it, such as 0xC0000139.
- The `goldens` job and the new one compare with goldens and rewrite them through `codecloud.e2e.golden`.
- Clojure has an adapter of its own, `codecloud.languages.clojure`. Names written with their namespace and code written as lists are fields of a catalog entry, `:qualified-names?` and `:lisp?`, where the renderer, the editor, and the search for a definition's uses asked for Clojure by name, and a page or file naming no language reads as plain text throughout. `:loading`, apart from the color `:family`, decides which languages share module loading and so count toward one another's import cycles.
- Each adapter names the resolvers its imports use, and `codecloud.model.resolution` keeps its resolvers in one table and throws for one it does not know. Tests check that every adapter's resolvers are known and that every analyzed language has a lexicon, and `src/codecloud/languages/README.md` names the parts of a language.
- A pattern in VS Code's `files.associations` decides a file's language before the catalog does, as in VS Code, so `*.h` mapped to C++ reads headers as C++.
- A huge or minified manifest is left out like any other file, and the catalog finds a file's kind through maps of extensions and file names built once.
- The browser harness's orchard data names the language of its pages and files, which it left to the Clojure default before.
- Git leaves out Python's bytecode caches and the examples' build folders.

### 0.4.4-12

- **Open its preview**, in the right-click menu of a Markdown, HTML, or SVG page, shows the page's file in a window of the cloud, as **Open in the Cloud** does from VS Code's explorer, so the window pins to the grid beside its source like any other.
- **Run a command…** opens a short list for the page's language, ahead of the whole palette. A Clojure page offers CodeCloud's and Calva's **Load/Evaluate Current File and Its Requires/Dependencies**, Calva's **Run Custom REPL Command**, where Clay's snippets live, and Calva Power Tools' Clay commands, and a Quarto page offers Quarto's **Preview**, each when its extension is installed. **Open the command palette…** comes last, or alone, and does what the item did before. The sky's right-click menu gains a **Run a command…** of its own, offering Calva's **Start a Project REPL and Connect** and **Connect to a Running REPL Server**, which the host runs through the new `:view/run-command`.
- **Go to it in the cloud** leads the right-click menu of a file or folder in the Views pane, and a click on one with Ctrl held, or Cmd on macOS, goes there too, its name glowing gold while the key is held over it, as a name in code glows. A file flies to its page and a folder frames its pages, which show first when the view hides them. Each flight now runs the layout ahead before it starts, so a page just shown, or one still moving into place, stands where the camera arrives. A flight set off in the moment after a change of view or arrangement keeps the camera where it went, where the framing of the whole cloud that such a change asks for pulled it back before.
- A cell of the grid zooms with a control whose − and + take a step, whose slider moves through the range, and whose box takes a percent typed in, and a double-click on the slider sets the editor's size again. A definition's preview takes the zoom of the cell its name is in, and the editor's size over the cloud, so the Views pane's **Preview zoom** and the `codecloud.definitionPreviewZoom` setting are gone. A press on a cell's header no longer rebuilds the header as the cell takes the focus, so the slider drags from the first press, and the control never starts carrying the cell.
- A line wider than a page's 100 columns wraps onto the rows below it, where it ended in an ellipsis before. A row breaks after the last space that lets it fit, each later row starts at the line's indent, and only the first row shows the line's number. A file's facts hold its wrapping as `:wrapped-lines`, and `:longest-line` counts columns with tabs at their stops. Text being edited wraps as it is typed, and the caret, selections, find's boxes, problems, the inspect key's glow, and the minimap follow the rows.
- Unit tests cover the wrapping, the rows a page draws, and a preview's zoom, and the `harness-panes`, `harness-grid`, `harness-cloud`, and `harness-editing` jobs check going to files and folders from the Views pane, a cell's zoom control and a preview at the cell's zoom, a wrapped Markdown line, and a line typed past a page's width. The polyglot fixture's README gains a paragraph long enough to wrap, and the harness's polyglot bundle is generated again, with pages for the README and `deps.edn`.
- A folder's right-click menu has a **Run a command…** that starts Calva's REPL or connects to one in that folder, as **… in src/server**, and the sky's runs them in the cloud's root, so Calva skips its menus of project roots and types. Featured commands name a folder through `${folder}`, `${relativeFolder}`, and `${projectType}` in their args, which `page-commands/with-variables` fills in as it fills a page command's command line.
- **Pin next to its preview**, in a Markdown, HTML, or SVG page's menu, and **Pin next to its source**, in its preview's menu, pin the two side by side in the grid's first two cells, opening the preview when needed and parting a pair that shared a cell.
- A large cloud does less work each frame. A page's geometry carries a key for its shape, so text tiles and minimaps check that key in place of the whole geometry, and tiles that outlast an edit match their lines by identity. A moved caret no longer measures every open buffer again. Pages off screen leave their drawing values until they show, only pages on screen are ordered for building, and the grid's layers and the camera's check cost little while nothing changes. While the camera moves, text builds for at most 4 ms of a frame, which leaves the rest of it to drawing. Easing lands on its target once the gap is too small to see, so a page at rest stops changing, and the check of whether a page looks different builds no sequences.
- A large folder's first reading spreads across the processor's cores. `codecloud.io.analysis-workers` starts a thread for each core but the extension's, eight at most, each running `dist/analysis-worker.js`, which the release, `cli`, and `test` tasks build from `codecloud.io.analysis-worker`. The analyzer reads every file's text first and then analyzes the files its caches lack in one batch, which goes to the threads when it keeps two of them busy with 16 files each, so on 32 files or more and three cores or more. The threads learn the cloud file's measures and the languages VS Code declares, file associations included, post each file's facts back as EDN, and stop when the batch ends. A batch the threads fail, or one too small for them, reads on the extension's thread, which lets the event loop turn every 16 files. `create-analyzer` takes `:bundle-directory` in place of `:grammar-directory`, `parser-for` moves to `codecloud.io.tree-sitter`, and `:wrapped-lines` is a plain map, since EDN carries no sorted maps, so facts read on a thread equal those read on the extension's.
- A file the cloud makes has its text known before VS Code's watcher reports it, so the hub credits it to no agent. Before, the watcher's follow-up raced the view's request for the new page's source, and on a busy machine it could come first and credit the file to an agent CodeCloud could not name.
- Unit tests check that the threads read every polyglot file as the extension's thread does, with a cloud file's measures and a language learned through a file association, and that a batch whose threads cannot start fails.
- CodeCloud's own cloud files stay out of the cloud in VS Code, where 0.4.4-11 read them as pages of the CodeCloud language.
- A cloud of thousands of pages spends less of each frame on its layout, which compares folders by number, and on ordering its pages by size.
- `codecloud.presentation.ui-state` keeps the initial state, the host's messages, and the routing, and each feature's handlers live in a namespace of their own, among them `navigation`, `edit-session`, `shown`, `arranging`, `display-settings`, `panes`, `search`, `view-filters`, `commit-history`, `agents`, and `new-files`, with the shapes handlers share in `handling`. Every feature hands `ui-state` maps of one shape, the REPL's and the assistant's included, and a test checks that no two features handle the same event or message.
- The VS Code API CodeCloud uses splits by area under `codecloud.vscode.api`, which keeps the module, VS Code's folder and version, disposables, files, URIs, and positions, commands, and the MCP server offered to VS Code's agents, beside `configuration`, `documents`, `editors`, `extensions`, `folders`, `panels`, `prompts`, `secret-store`, `terminals`, and `theme`.
- `analyze-commit` and `ignored-entries` in `codecloud.io.analyzer` read as named stages, without the nesting they had.
- Names that shadowed ClojureScript's own functions or other definitions are renamed, code repeated across namespaces is shared through helpers, and docstrings are shortened, or dropped where the code says enough.
- The suite gains `many-files` and `vscode-many-files`, which generate a folder of 20,000 files, or as many as `CODECLOUD_E2E_MANY_FILES` names, in the system's temporary folder. `many-files` checks that the command line reads it outside git and as a repository, reads the first 6,000 source files and says how many it skipped, and bundles it with its commit for the harness, which counts and draws the pages without errors. `vscode-many-files` opens the folder in VSCodium and checks the notice, the totals by language, and that neither the extension host nor the analysis failed. Both passed at 100,000 files.

### 0.4.4-11

- In VS Code, a file in a language CodeCloud does not list, such as Zig, Elixir, Haskell, Scala, or Swift, reads as a page of that language whenever VS Code or an installed extension declares it, by its extension, its file name, or the workspace's `files.associations`. The page goes by VS Code's name for the language in the legend, the Views pane, and the inspector, a box in the Views pane hides the language as it hides any other, and the Language layer marks it unclassified, as it marks the ten languages highlighted without adapters. Plain text, logs, and lists of ignored paths stay among the files the cloud leaves out, as do files no extension claims. The host learns the languages as CodeCloud starts, and again as extensions or file associations change, reading open clouds again with them.
- The host colors such a page with the TextMate grammar VS Code uses for its language, built in or contributed by an extension, through vscode-textmate and vscode-oniguruma, the MIT-licensed libraries VS Code colors with, and sends the tokens through the new intent `:syntax-tokens`. A grammar that includes or injects another loads that one too. Each scope takes the nearest of the cloud's kinds of token, so the page wears the theme's colors, and the semantic tokens from 0.4.4-10 recolor on top. CodeCloud's log names each grammar as it first colors a page.
- The pages that 0.4.4-10's language features reach now include these, so a page whose extension runs a language server takes its definitions, hovers, jumps, and uses as a Java page does. Previews under the inspect key take the host's colors as pages do, on these pages and on those semantic tokens color.
- `:host/init` carries `:editor-languages`, each language's id, name, extensions, file names, and line comment marker, which the view learns before the rest of the message, so pages in those languages read as theirs. The catalog keeps them beside its own, and the command line reads such a list from the EDN file `--languages` names, writing it into the bundles the harness draws.
- The provider extension in `test/e2e/fixtures/provider` declares Nimbus, a language of its own with a grammar, a configuration, and symbols, and `vscode-features` checks that a Nimbus file reads as a Nimbus page whose definitions come from the extension's symbols and whose grammar colors it. The `features` fixture holds a Nimbus file, the harness learns Nimbus from the bundle and colors the file from patterns, and `harness-asking` checks its name, colors, and definitions. Unit tests cover the languages the catalog learns, the reading of extensions' manifests, how scopes map to kinds, and the grammar runner on a real grammar.
- The extension bundles vscode-textmate 9.3.2 and vscode-oniguruma 2.0.1, with Oniguruma's WebAssembly of about half a megabyte and the libraries' licenses and notices in `dist`. Theme files and language configurations share one reader of JSON with comments.

### 0.4.4-10

- The cloud asks its host by intent, and the host answers with what its editor knows. In VS Code, a page CodeCloud reads without an adapter, such as a Java or Go file, takes its definitions from the file's symbols and its colors from the file's semantic tokens, which the language extensions VS Code runs provide. Its definitions list in the inspector and preview under the inspect key as any page's do.
- On such a page, the inspect key over a name the cloud does not define shows the editor's hover for it, rebuilt from harmless elements, Ctrl-click flies to where the language server says the name is defined, or opens a place outside the cloud in VS Code's editor, and Ctrl+Shift-click, Cmd+Shift-click on macOS, offers a menu of the places in the cloud that use the name. A language server that starts with VS Code reads files late, so the cloud asks about a file's symbols and colors again for half a minute while nothing answers.
- A Markdown window shows a page the window's local server serves at the file's own address, rendered by VS Code, with the scripts and styles extensions add to Markdown previews, such as one drawing Mermaid diagrams, run as they ship. A strict content policy lets only those scripts run. Typing in VS Code's editor updates the page in place and tells the extensions' scripts, as VS Code's preview does, so the window keeps its scroll.
- Notebooks open in windows through VS Code's own reading of them, from **Open in the Cloud**, the windows menu, or a notebook's tab: Markdown cells rendered as the preview renders them, and code cells with the outputs VS Code holds, each in its richest kind of HTML, picture, or text. The window follows the notebook as its cells change or run.
- The windows menu lists the files VS Code's tabs show. A click flies to a text file's page, opens an image, PDF, or notebook in a window, as its tab shows it, and shows any other file in VS Code.
- The browser harness answers the view's questions as an editor's language features would, from patterns, and stands in for VS Code's tabs, and `harness-asking` drives both on the new `features` fixture. `vscode-features` drives them in VS Code with `test/e2e/fixtures/provider`, an extension standing in for language and preview extensions, which `launch!` loads through `:extension-paths`.

### 0.4.4-9

- Markdown, EDN, JSON, YAML, TOML, CSV, XML, SVG, Mermaid, and text files join the cloud as pages of their text, a dimension apart from the languages. The Views pane lists them under **File types**, where each box hides its type's pages as a language's box does, and their pages edit in the cloud as code does. Lock files such as `package-lock.json` stay out, and a cloud file's `:languages` names file types too.
- A Markdown window shows the file as VS Code's own Markdown preview renders it, with the markdown-it plugins extensions add. The cloud keeps only harmless elements of what VS Code returns, so no script in the file runs, and renders the Markdown itself where VS Code cannot. This is the first of the host's capabilities, things the cloud asks of its editor by intent so the editor's features come up into the cloud instead of being written again inside it.
- `--gpu` asks Chromium which renderer it draws with before the jobs start, names the GPU it found, tries Linux's other graphics backends, and draws in software when no GPU answers, so it works on any GPU Chromium supports. `.github/workflows/suite.yml` runs the suite on GitHub Actions in three shares when started from the Actions tab.

### 0.4.4-8

- On Windows, the hub names files to agents with forward slashes, as the cloud's tools do, where it wrote `src\eeg\filters.py`.
- A driver of the suite that ends, however it ends, closes the VS Code windows and other programs it started, and deletes their folders once they have exited, which Windows requires.
- Drawing in software, each job's Chromium spreads its frames over every core, so a run takes at most four jobs at once; with `--gpu`, it takes one job for every two logical cores.
- `clojure -M:build test` shows what a crashed test run wrote to its error output, which the build dropped.

### 0.4.4-7

- The test suite lives in `test/e2e`. `npm run e2e` runs the unit tests on Node and the JVM, goldens for the analyzer, twelve browser harness drivers, and seven drivers of a real VS Code, VSCodium, with a stand-in for Claude Code. Jobs run in parallel across the machine's cores, longest first, and a failed job runs again alone, reported as flaky when it then passes. `test/README.md` and `test/e2e/README.md` describe both.
- `clojure -M:test-jvm` runs the JVM tests.
- Typing in VS Code's editor counts as the person's change while an agent is connected. VS Code marks a saved file unsaved a moment after the keystroke, and CodeCloud judged the keystroke before the mark arrived, so the first keystroke after a save went to an agent.

### 0.4.4-6

- Edits in the cloud reach their file again after an agent or another program changed it while the cloud was not editing it. The cloud took up the file again from the text it knew before the change, so VS Code set its edits aside, and the page showed edits the file never got.
- An edit that no longer fits its file brings the file's text back to the cloud, where it used to vanish without a word, and a cloud whose view reloads starts its files' editing afresh, so a reload sets no edits aside either.
- When an agent changes a file holding edits made in the cloud and not yet saved, the notice says so, and that saving them asks whether to overwrite the agent's change. A save VS Code refuses, as then, says so in the cloud as well as in VS Code's own notice. Notices show above the side panes, which hid the end of a long one in a narrow view.

### 0.4.4-5

- Each grid cell holds tabs, as an editor group in VS Code does, of pages, windows, REPLs, and shells. **Pin as a tab beside**, in a page's or a window's right-click menu while the grid has room, adds it to the cell clicked last, and once four cells fill the grid, **Pin to the grid** does the same. A click on a tab shows it, its × sends it back to the cloud or the REPL pane, dragging it onto another cell moves it there, and its right-click menu moves it to a cell of its own or beside another cell's tabs. Grids remembered from earlier versions open as before, one tab to a cell.
- Each cell zooms on its own, from half the editor's size to three times it, by the − and + in its header, by Ctrl+scroll, or Cmd+scroll on macOS, anywhere over the cell, and by a trackpad's pinch, and the percent between the buttons sets it back to the editor's size. A page draws larger and scrolls at its zoom, a window lays out narrower and draws larger, and a shell draws larger in fewer columns and rows, which the program it runs learns. Each cloud remembers each cell's zoom, and the legend lists the new gestures.
- Over a cell of the grid, Ctrl+scroll zooms the cell even where holding Ctrl previews a definition, as an editor in VS Code zooms instead of scrolling its hover, and the preview closes. In the cloud, the wheel scrolls a preview as before.
- The rows of each column of the grid resize on their own, so the border between one column's cells moves without the other column's.
- The REPL pane's pin button pins the REPL or shell it shows to the grid, where it takes the keyboard as in the pane, and the pane marks the tab and offers **Bring it back here**. A REPL or shell the grid held starts afresh in its cell when VS Code opens the cloud again.
- A shell tab is a terminal. xterm.js draws it in the colors and font of VS Code's terminal, and the pseudoterminal library VS Code ships runs the shell VS Code's terminal starts, so Claude Code takes its arrow keys and draws in its own colors in the tab, and editors and other full-screen programs work too. Every key goes to the program but F1, Ctrl+P, and Ctrl+`, Ctrl+C copies while text is selected, and Ctrl+V pastes. Output arrives in batches with flow control, so a program writing fast leaves the cloud responsive, and a tab shown again replays its screen. Where the library cannot load, a shell tab reads lines from a VS Code terminal as before.
- **Claude Code**, in the REPL pane's + menu, **Start Claude Code here**, in the Coworkers pane while no agent is connected, and the new command **CodeCloud: Start Claude Code in a Shell Tab** open a shell tab that starts Claude Code, and the cloud follows it once it connects. `codecloud.agents.claudeCommand` names the command, for an installation off the `PATH` VS Code started with.
- **Connect an Agent** registers the hub with Claude Code in the background, running `claude mcp add` once `claude mcp get` finds the hub missing, and says so in a notification, opening no terminal. A failure offers to run the command in a terminal or copy it. **Claude Code here**, beside it, starts Claude Code in a shell tab.
- In a tab joined to one of VS Code's terminals, a program that `codecloud.shell.fullScreenCommands` names, such as `claude`, `vim`, or `htop`, shows in VS Code's terminal at once, and once any other program starts drawing over the screen, the tab says so and stops reading it.
- The Coworkers pane shows how each agent stands, each state with a mark of its own. A ring with a check shows an agent connected and ready with no task taken yet, a turning arc one at work, with what it does, a pause one connected and idle, an arrow one reconnecting, and a crossed ring one disconnected. Under each agent, the pane counts its subagents at work and those it created, and above the list, the agents connected.
- The toolbar's badge, the Coworkers pane, and the status bar count the same agents, those connected now. An agent connecting again takes its own place, so it counts once, and a session that never listened or called a tool, as a client checking that the hub answers opens, counts for none.
- An agent that quit shows as reconnecting for the three seconds Claude Code needs to open a new stream after a dropped connection, then as disconnected for ten seconds, and then leaves the list, where it took half a minute before. The line under the cloud's name says when the agent the camera follows reconnects or disconnects.

### 0.4.4-4

- A large cloud stays quiet while nothing moves. A still cloud whose frames cost more than a few milliseconds draws only often enough that drawing takes a fifth of the time, at least once a second, so typing into a terminal, a shell tab, or VS Code itself keeps its turn, and the cloud draws every frame again the moment anything moves or changes. Edges whose pages hold still are written once, and the time a frame gives to drawing text and minimaps counts only the drawing.
- Each analysis sends the view only the pages that changed, the snapshot's difference from the one the view holds, so an edit to one file of 1,800 sends a few kilobytes where it sent nine megabytes, which took the host and the view two seconds between them on the test machine. A view holding another snapshot asks for the whole one.
- Changes inside files leave the layout where it stands. A new snapshot starts the layout again only when pages come or go or the links between them change, and a page grown by more than a few percent wakes its neighbors to make room. The layout steps at the same pace however often frames come, so a large cloud settles as soon as a small one.
- Analyses wait until changes pause for as long as the last analysis took, so an agent writing file after file into a large codebase costs one analysis rather than one a file.
- A page asks for its source text only to draw from it. A cloud with more pages on screen than the view keeps text for asked for text over and over while at rest, to draw minimaps it had drawn already; a minimap, once drawn, needs no text, and a cloud opening draws its minimaps a few at a time while it rests.
- The cloud opens on its settled layout. The layout's first steps, taken before the first frame, reached the pages only with the next snapshot, so a small cloud showed the layout of its first frame until then.
- An agent shows in the Coworkers pane the moment it connects, before it reads anything, with **Follow** beside it, and the coworkers tool tells other agents it has yet to start. Starting `claude`, `codex`, `opencode`, or `gemini` in any of VS Code's terminals with shell integration makes the cloud follow that agent once it connects, and a line under the cloud's name says which agent the camera follows, or that the cloud waits for one, and after twenty seconds without one offers the ways to connect it.
- `F`, **CodeCloud: Follow an Agent**, and **Follow the next agent to connect** in the Coworkers pane follow the agent that connected last, or wait for the next. `F` again or Esc stops.
- An agent that listened for the hub's messages, as Claude Code does, leaves the hub's list half a minute after its last stream closes, so an agent that quit leaves the list within a minute.

### 0.4.4-3

- Find and replace in the file being edited. Ctrl+F, or Cmd+F on macOS, opens a bar at the top right of the view, under the toolbar, seeded with the selection or the word at the caret, boxes each match on the page in light green, the current one stronger, and counts which match is current. Enter, Shift+Enter, F3, and the arrows step through the matches, going round at either end, and the camera glides to a match off the screen. Switches in the query field match case, whole words as the file's language reads them, and regular expressions, also by Alt+C, Alt+W, and Alt+R. With no file edited, Ctrl+F first puts the caret into the page brought closer.
- Ctrl+H, or Cmd+Alt+F on macOS, adds the replace row. Enter there replaces the current match and moves to the next, and Ctrl+Alt+Enter replaces every match as one change, which one undo takes back in the cloud and in VS Code's editor alike. A regular expression's groups reach the replacement as `$1` to `$9`. The cloud keeps the find's keys from VS Code's keybindings.
- The inspector hides entirely, by `I`, by the eye in its header, or by **Hide the inspector** under the Views pane's **HUD appearance**, and comes back the same ways. The choice holds for every cloud.
- Packaging leaves out every hidden file and folder, such as the caches clj-kondo, clojure-lsp, and Calva write while the folder is open in VS Code. `vsce` could read one of them while it changed and stop with "file data stream has unexpected number of bytes". The build also tries again a file another program holds, which Windows reports as a busy resource, and waits for `dist` to settle before packaging.

### 0.4.4-2

- A definition's preview is a window onto its file. While the inspect key holds a name, the wheel scrolls the preview down past the definition or up above it, the preview growing to the window's height before its lines move, and the camera stays where it is. A mark at the preview's edge shows where in the file it stands.
- The Views pane gathers its first switches under **HUD appearance** and the preview's under **Code peeking**, where the **Preview zoom** slider, or the `codecloud.definitionPreviewZoom` setting, draws the preview's code from half to twice its usual size.
- Jumps to definitions join a trail walked as a browser walks its history. Alt+Left, a mouse's back button, or the back step under the cloud's name flies back to the view a jump left, and Alt+Right, the forward button, or the forward step takes the jump again, each step named for where it goes. The cloud keeps Alt+Left and Alt+Right from VS Code's own keys for going back and forward.

### 0.4.4-1

- The inspect key: Ctrl, or Cmd on macOS, held over readable code lights the token under the pointer. A name the cloud defines glows gold, and its whole definition opens beside the pointer with its namespace, file, and line numbers, colored as pages color code: the definition a Ctrl-click on the name goes to. A bracket glows with its partner, a keyword lights the form it names, a reader mark the form it marks, and a literal the brackets of the collection holding it and the name of the call it feeds. Moving off the name or letting go of the key closes the preview, and the wheel scrolls one taller than the window.
- **Preview definitions while Ctrl is held**, in the Views pane, and the `codecloud.definitionPreview` setting turn previews off, leaving the glow and Ctrl-click.
- Clojure names go to their definitions through their namespace's aliases and refers, so a library's name or a local finds nothing where it found an unrelated definition of the same name before. Ctrl-click reads the name under the pointer as the gold does.
- The extension is packaged under the CodeCloud publisher the Marketplace lists it under, and the README's Getting started points to the Marketplace and the GitHub releases.

## 0.4.3, pre-alpha

### 0.4.3-6

- The cloud answers Ctrl+Alt+R, Cmd+Alt+R on macOS, itself, before VS Code and any extension's keybindings see the keys, so **Run a command…** opens for the page in hand wherever the keyboard is in the cloud, a box in a pane included. `C` opens the same list while nothing is typed.
- **Ignored**, at the foot of the Views pane and closed until opened, lists what the cloud leaves out, from what git ignores and the folders CodeCloud always passes over to what the cloud file's `:ignore` names and files of a kind CodeCloud does not read, each saying which. A folder opens to what it holds, and a box brings a folder or file into the cloud, where its pages show gray in a plain cloud and the inspector says why. Each cloud remembers the choice, and its own files come first under the file limit.

### 0.4.3-5

- **CodeCloud: Run a Command for the Page**, Ctrl+Alt+R or Cmd+Alt+R in the cloud, offers every command VS Code's extensions contribute and runs the one picked for the page in hand, the page being edited, brought closer, or under the pointer, as **Run a command…** in a page's right-click menu does, which now shows those keys beside it. From VS Code's own editor, the command offers the same list for the file there.
- The Views pane lists the open windows after its folders. Unchecking a window hides it from the cloud while it stays open, remembered with the cloud's windows, and a hidden window pinned to the grid still shows in its cell. A click on a window's name, there or in the windows menu, shows it again and flies to it.
- `T` switches **Auto-hide the toolbars**, and the switch says so, as the Arrange pane's spacing now names `[` and `]`.
- Three numbers used in one place each moved into the function using it, the Oklab conversion works out one weight of each row from the other two, since its rows sum to one, and the helper for an outcome without effects says that it takes a changed state.

### 0.4.3-4

- **Auto-hide the toolbars**, a switch in the Views pane, hides the toolbar, the cloud's name, and the timeline until the pointer reaches the top or bottom edge of the view, as a taskbar hides, and they slide back a moment after it leaves. The grid fills the whole view meanwhile, and the bars return on glass over it. A bar holding the keyboard's focus, such as the toolbar while its address field is typed in, stays, and the choice holds for every cloud.
- wavescope's reads around a line, `query_wavelet_context` and `get_cursor_context`, give agents the exact lines nearest the line alone, leaving out the medium and coarse bands and the peaks, which mostly repeat those lines, and so cutting such a read by about half. **Add the medium and coarse bands**, in the Coworkers pane, or `codecloud.agents.wavescopeBands` set to `all`, brings them back for a large codebase, and connected agents list their tools again with descriptions to match.
- `get_summary_at_scale` lists its lines in order of line. wavescope listed a summary's peaks by strength, with the gaps between them marked in that order, and the hub sorts the peaks and marks the gaps again.
- The title tells the grid where it ends even while it hides, so the grid's top returns below the title when the switch is turned off.

### 0.4.3-3

- A page's right-click menu runs commands for its file. **Run a command…** lists the commands VS Code's extensions offer, labeled as the command palette labels them, and runs the one chosen with the page's file in the editor group holding the cloud, its caret where the cloud's caret stands or at its first line, then brings the cloud back. Commands that act on the editor's file, as Calva's and Calva Power Tools' **Clay: Watch file** do, so act on the page.
- The `codecloud.pageCommands` setting adds commands of your own to every page's menu, each a VS Code command with any arguments a keybinding would give it, or a command line run in a terminal of its own with `${file}`, `${relativeFile}`, and `${line}` put in. A command naming a `window` shows that address, or that port on this computer, in a window once it runs, and running it again reloads the window.
- A window for a server on this computer waits while nothing answers at its port, trying each second for five minutes and saying what it waits for, so a window opened beside the command that starts a Clay notebook, a Jupyter server, or any other server shows the page once the server is up.
- A port alone, such as `1971`, stands for `http://localhost:1971` in the windows menu's field and in **Show a Web Page in the Cloud**, with any path after it, as in `8000/docs`.
- A web address in the REPL pane's output is a link, and a click shows its page in a window.
- Agents' badges, pins, bands, glows, and change chips show on pages pinned to the grid, kept inside their cells.
- The Views pane's **Color the toolbar's icons** switches the icons at the top right between their own colors and the text color, white on a dark sky, and the choice stays in `codecloud.toolbarColors`.
- A window under the pointer no longer opens an empty tooltip beside it, and **Open in the Cloud** finishes as soon as it shows its notice, so a page command running it brings the cloud back at once.

### 0.4.3-2

- Grid cells rearrange and resize. Dragging a cell's header onto another cell trades their places, and the cell under the pointer shows an outline before the drop. The gaps between cells are borders, dragged to share the width between the columns or the height between the rows, and a double-click on one evens the cells beside it. The grid keeps its borders with its cells for each cloud.
- Simple takes a color of its own. The row at the foot of the sky button's list picks it, and the `codecloud.simpleColor` setting keeps it. The chosen color fills the sky overhead and brightens toward the horizon, pages take their day look on a light color and their night look on a dark one, and **Default** returns Simple to the editor theme's colors.
- The **Night Library** joins the environments, a maze of dark wood paneling, red carpet, and warm lamps with night pages.
- A maze's walls are boxes 16 centimeters thick with posts where they meet, so a wall seen end on shows its end where a line one pixel wide stood before.
- The icons at the top right each take a color of their own. The `codecloud.toolbarColors` setting draws them plain, in the text color, or names colors by icon, `{"all": "#ffffff"}` making them all white.
- The Views pane holds two switches at its top, **Show names only (N)**, which moved there from the toolbar, and **Hide totals and hidden folders**. `N` still switches names on and off.
- The Arrange pane's last button reads **Reset to default** and puts back everything the pane changes, the arrangement, the headers, the colors, the spacing, and pages moved by hand. The sky's right-click menu offers **Reset page positions** and a page's menu **Reset its position**.
- The assistant's pane says that it offers insight into the code while agents connected through MCP can also edit it.
- The dock's borders, the grid's borders and headers, and a window's bar keep the pointer while dragged, so crossing a window's page no longer drops the drag.

### 0.4.3-1

- Windows float in the cloud beside the code, each showing a web page, an HTML file with the scripts, styles, and pictures beside it, Markdown, a PDF, or an image. The toolbar's windows button opens a menu with a field for a web address, a choice of file from the workspace folder, and the open windows, and VS Code opens them through **Open in the Cloud**, in the right-click menus of the explorer and of an editor's title, and **Show a Web Page in the Cloud**. Each cloud remembers its windows and where they float.
- A window faces the camera, and shows one pixel to a pixel when the code around it shows at the editor's size. A click lets the pointer through to it until the pointer leaves, its bar drags it, and its buttons reload it, pin it to the grid, open it in VS Code or the browser, and close it. A double-click flies to it, showing the whole cloud takes in the windows, and a window too far off to read wears its title as a label, as pages do.
- Windows stay current. Markdown follows its editor as it is typed in, an HTML page reloads when any file in its folder changes, and PDFs and images reload with their files. A web page's address passes through VS Code, so a local server in a remote workspace arrives through a forwarded port. An HTML file comes from a server that listens only on 127.0.0.1 and answers only under a random path, so other pages cannot reach the folder. pdf.js, which ships inside the extension, draws each page of a PDF as it scrolls near the view.
- The grid pins up to four pages or windows to the screen, laid out as VS Code lays out editor groups. One fills the view, two share it in columns, a third stacks with the second on the right, and a fourth makes two rows of two. **Pin to the grid**, in the right-click menu of a page or a window, adds one, `G` or the toolbar's grid button shows and hides the grid, and each cell's header sends its page or window back to the cloud. Each cloud remembers what its grid holds.
- A pinned page shows its code at the editor's size in one column, scrolls under the wheel, and edits as anywhere in the cloud, and a flight to one of its lines, from Go to definition or a place the assistant names, scrolls its cell there. A pinned window works as it does in the cloud, and resting the pointer on its cell lets the pointer through.
- Unchecking **Totals and hidden pages under the name**, a box in the Views pane, hides the totals and the list of hidden pages under the cloud's name, and the choice holds for every cloud.

## 0.4.2, pre-alpha

### 0.4.2-10

- A color layer in the cloud file can shade pages by how often one of its flags matches, as `:database-calls {:flag :database :colors ["gray" "purple"]}` does, so a question such as which namespaces make the most database calls takes a flag and a layer. Matches shade along the logarithm, as lengths do, so a page with a few shows beside one with many.
- `:weights` in the cloud file weigh any measurement toward importance, such as `{:dependents 0.5}`, where only functions, uses, and lines counted before. The measurements live in one map, `codecloud.model.metrics/measurements`, and one added there is one `:weights` and `:color-layers` accept.
- The timeline gives a commit's age as the Coworkers pane gives an agent's, in minutes, hours, days, months, or years, from the one `codecloud.counting/ago`.
- The README's **Making your own** section names where each addition goes, from a room in settings and a flag in the cloud file to a backdrop, a measurement, an arrangement, a tool for agents, and a language.
- Helpers copied between namespaces gave way to shared ones, `codecloud.io.task/coded-error` for the errors of the MCP and nREPL clients, `codecloud.render.planes/pooled-mesh!` and `dynamic-attribute` and `codecloud.render.dom/pooled-element!` and `fit-height!` for what several layers drew alike, and `codecloud.languages.structure/depths` for the nesting of brackets and of shell's words.
- Long functions in the page details tool and the cloud's key handling split into named steps, locals that hid a `clojure.core` function or another namespace's name took names of their own, docstrings that only restated a name are gone, and the longest are shorter.

### 0.4.2-9

- The sky button chooses the environment the cloud floats in, and resting the pointer on it lists every environment with the chosen one checked. A click still steps to the next one, and the choice stays in the `codecloud.sky` setting as before.
- **Simple** is the first look. It draws a plain gradient behind the cloud, each folder as one flat disc, and at most 30 frames a second, so a large codebase or a modest computer starts light, and the skies are a click away. Anyone who never set `codecloud.sky` opens in Simple from now on.
- **Backrooms** draws an endless office around the cloud, room after room of mono-yellow wallpaper and damp carpet under ceiling tiles whose fluorescent panels flicker now and then.
- The `codecloud.spaces` setting describes spaces of a person's own, each one room or rooms in every direction, with a color and a pattern for the walls, the floor, and the ceiling, lamps, a haze for far rooms, folders as clouds, discs, or nothing, and pages in their day or night look. Described spaces join the list under the sky button as soon as the setting changes.
- Environments are data in `codecloud.presentation.environments`, and each kind of backdrop, the sky, the plain gradient, and rooms, is a module of its own in `codecloud.render`, so another environment takes an entry in the list, and a new kind of backdrop one module more.

### 0.4.2-8

- The side panes share a dock on the right of the view, so Views, Arrange, Coworkers, the assistant, and the inspector open together, one above another, where opening one used to close the rest. Each pane's chevron minimizes it to its header and expands it again, dragging the border between two panes shares their height, and dragging the dock's left edge sets its width. The dock keeps its width, the panes' shares, and which panes are minimized between sessions, and Esc still closes the panes one at a time.
- Following an agent frames its line at a lower zoom, so more of the code around it shows. A flight to a line, whether following, Go to definition, or a place the assistant names, puts the line in the part of the view the panes leave, its start clear of the dock and its code centered there when it fits, and above the REPL pane when that pane covers the lower half of the view. A page flown to after a double-click is centered in that part too. When an agent reads a whole file, Follow shows its page whole, and the Coworkers pane names the file without a line.
- The cloud's tools for agents are records, one per tool in a namespace of its own under `codecloud.agents.cloud-tools`, each holding the tool's description for MCP, its answer, the files it reads, and the lines it marks as read. `codecloud.agents.cloud-tools` gathers them in a registry, so a new tool takes one namespace and one entry there.
- Each language's reading of its structure lives in that language's namespace, `codecloud.languages.python`, `javascript`, `css`, and `shell`, and `codecloud.languages.structure` keeps the scanning they share.
- The VS Code host's handlers for the view's messages sit with their feature in `codecloud.vscode.session.snapshots`, `editing-messages`, `repl-messages`, and `agent-messages`, each adding its methods to one multimethod, and `codecloud.vscode.session` keeps the view's lifetime and preferences.

### 0.4.2-7

- Every report an agent makes costs it tokens, so how much agents report is now a choice, made with the **Reporting** buttons in the Coworkers pane or the `codecloud.agents.reporting` setting. **Full** keeps every report, **Agents** leaves subagents quiet, **Brief** has agents announce each task once, without lines, and withdraws pins and the list of coworkers, and **Off** withdraws the reporting tools. Connected agents list their tools again when the level changes, the hub's instructions ask only for what the level wants, and at every level the cloud still shows what agents read through the hub and the lines they change.
- The assistant asks Anthropic to cache the conversation, so each turn pays a tenth or less for what came before, and CodeCloud's output channel logs how many tokens each reply read from the cache, wrote to it, took uncached, and gave back. `codecloud.assistant.cacheLifetime` keeps the cache an hour in place of five minutes.
- The two load commands are **Load/Evaluate Current File** and **Load/Evaluate Current File and Its Requires/Dependencies** wherever they appear, in the command palette, the REPL pane's load button, the keys legend, the chord's status line, and the pane's log.
- A REPL connection closed while it was opening no longer leaves its tab unable to connect again.
- Reading the code again after a save or an edit in the cloud skips what stayed the same. A file whose size and times are unchanged is not read again, a reading that finds every file as it was keeps its snapshot and sends nothing to the view, and resolving C and C++ includes takes half the time. After typing in the cloud, a codebase whose readings take long waits longer before the next. Facts read from history no longer crowd out the working tree's, so browsing many commits never makes the working tree parse again.
- A long reply from an nREPL server, arriving in many pieces, is read once, where each piece made the client read the reply again from its start.
- A shell tab shows the words of programs that place them by column, as Claude Code does, with the spaces between them, and the escapes that save and restore the cursor no longer leave a 7 in the tab and hold back the rest of the output. A program that draws over the terminal in place gets a note in the tab, which brings up its terminal in VS Code's panel, where the program works as drawn. The REPL pane moves back into view when the view grows shorter, as when that panel opens below the cloud, and returns to its place once there is room.
- Namespaces that shared a name across layers carry their layer in it, `-state` for the view's state, `-host` for VS Code, and `-view` for drawing, so the REPL's three are `codecloud.presentation.repl-state`, `codecloud.vscode.repl-host`, and `codecloud.render.hud.repl-view`, and those of the assistant, editing, forms, presence, and the sky follow suit. The model's and the agents' namespaces keep their names.
- Copied helpers gave way to shared ones, `codecloud.io.task/error-text` for error messages, `codecloud.counting` for counts and times in words, and `codecloud.render.planes` for the unit square and the rectangles drawn over pages. The longest docstrings are shorter.

### 0.4.2-6

- With Calva installed, the REPL pane's + menu offers Calva's REPL, a tab that joins the REPL Calva has connected through Calva's extension API, so the cloud and Calva's output window share one session. Code from the tab, and from the pages while it evaluates, runs in Calva's ClojureScript session for a `.cljs` file and its Clojure session for a `.clj` file, and shows in Calva's output window under CodeCloud's name, while what Calva evaluates from its own editors and output window shows in the tab. Code for a namespace the REPL lacks gets its file's `ns` form first, as in other REPL tabs. A tab opened before Calva connects joins once it does, leaves when Calva's last REPL disconnects, and joins again when code is typed into it. Its stop button stops the tab's evaluation on Calva's nREPL server, then runs Calva's interrupt command, which stops the rest of what Calva runs; Calva's command alone would wait for the busy session.
- Evaluation keys follow Calva's, in the cloud and in VS Code's editor. Ctrl+Enter evaluates the form at the caret, Ctrl+Shift+Enter the form enclosing it, and Alt+Enter the top-level form, while Ctrl+Alt+Enter, Shift+Alt+Enter, and Ctrl+Shift+Alt+Enter evaluate the enclosing form, the top-level form, and the file up to the caret, closing the brackets open there. Ctrl+Alt+C Enter loads the file, Ctrl+Alt+C Shift+Enter loads it after what it requires, and Ctrl+Alt+C Ctrl+Alt+D interrupts the evaluations, the top of the cloud saying what the chord's second key does. Ctrl+Shift+Enter and Alt+Shift+Enter no longer load files, and in the cloud Cmd works for Ctrl on macOS.
- VS Code's editor gains Evaluate the Enclosing Form, Evaluate the Enclosing Form up to the Caret, Evaluate the Top-Level Form up to the Caret, Evaluate the File up to the Caret, and Interrupt the Evaluations, on the same keys, which still stand aside while Calva's keybindings are on.
- Esc clears results in VS Code's editor only in a Clojure editor that shows some and has nothing selected, so elsewhere it still clears selections and reaches Vim and Calva's REPL window.
- A line typed into a shell tab while a command runs goes to that command as input, so the tab answers a prompt and talks to a REPL or another program started in the terminal. Before, VS Code's shell integration pressed Ctrl+C to run the line as a command of its own. The tab runs while any command typed in it or in VS Code's terminal panel does, its prompt giving way to the program's. The + menu leaves out terminals an extension draws itself, such as Calva's output terminal, since no shell runs there to take commands.
- Keys the REPL pane, the search box, and the assistant's box do not answer reach VS Code, so the command palette and quick open work while typing there.
- The REPL pane opens wider, so three tabs fit, keeps its + button beside the tabs, shows the active tab when the tabs outgrow the strip, and scrolls them sideways with the wheel.
- Code that moves namespaces itself, such as a selection ending in an `in-ns` form, no longer makes CodeCloud take the REPL for one that ignores the namespace asked for. On nbb, an `in-ns` form typed into the pane moves the tab into its namespace, sent as the `ns` form nbb follows.
- When the connection closes during a load, the file cut off no longer counts as loaded and the files after it wait. The `ns` form sent ahead of code in a namespace the REPL lacks carries its own line in its file, and a file whose `ns` form names another namespace sends nothing in its place. A value the server cut short ends in an ellipsis, and a REPL that cannot interrupt says so beside the evaluation.
- When the pane's own code moves the tab into another namespace, the tab takes the file of the cloud holding it, so a namespace the REPL lacks loads from the right file.
- The REPL's host side has tests of its own against stand-in servers answering as Clojure's nREPL and nbb do.
- Docstrings describe in sentences what they once listed after a colon, the longest are shorter, and the view's handlers share their helpers from `codecloud.presentation.handling`. Two functions nothing used are gone.

### 0.4.2-5

- Brackets and double quotes typed in the cloud come in pairs, the caret between them, and typing the closing one where it stands steps over it. Typed over a selection, they wrap it, and Backspace between an empty pair takes both. Strings, comments, and the character after a backslash take every character as typed.
- Enter starts a Clojure line where cljfmt puts it, as Calva's formatter does, with the bodies of `defn`, `let`, and their kin two spaces in, the arguments of a call under its first, and the elements of a collection inside its bracket. Inside a string, the new line lines up under the opening quote, as docstrings do.
- Tab formats the top-level form at the caret, and Shift+Alt+F the whole file, through VS Code's formatter, which for Clojure is Calva's when it is installed, following the project's cljfmt settings. Without Calva, CodeCloud indents Clojure as cljfmt does by default. A format is one change that undo takes back, and Tab still indents a selection and code in other languages.
- The bracket beside the caret and its partner are tinted, and a pair of different kinds, or a bracket without a partner, turns the color of errors.
- The problems VS Code knows of in the cloud's files underline the code they cover, red for errors, amber for warnings, and blue for information, which brings in clj-kondo's findings through Calva or clojure-lsp. Resting the pointer on such a line lists its problems, even on the page being edited.
- A new file button on the toolbar, and **New file** in the menus of pages, folders, and the sky, make a file, named in VS Code's input box starting in the folder at hand, with any missing folders made. A Clojure source file starts with an `ns` form naming the namespace its place implies, read from where the cloud's namespaces keep their files, and the cloud flies to it with the caret below that form. A file the cloud shows read-only opens in VS Code's editor instead.
- An empty file can be edited in the cloud, its page holding one line for the caret.
- Code from a Clojure file without an `ns` form runs in `user`, or in `cljs.user` for a `.cljs` file, as Clojure runs a script, and loading such a file moves into that namespace first. Before, it ran in whichever namespace the REPL held last.
- A form left unclosed no longer stops evaluation elsewhere in its file. A form opening at the first column of a line ends any form left open above it, so the forms below it still evaluate. An error printed as `null`, as a StackOverflowError is, shows its class.
- Esc takes away evaluation results and notices before it stops editing, and in VS Code's editor it clears the results shown after the code.

### 0.4.2-4

- The cloud gains an assistant. `Q` or the toolbar's assistant button opens its pane at the right of the sky, where a question about the codebase goes to the model the person picked, which reads the code through the agent hub's tools before it answers. The reply streams in as Markdown, with lists, tables, and code, and a place written as `path:line` flies there when clicked, the line centered beside the pane.
- **CodeCloud: Choose the Assistant's Model**, also behind the pane's model button, lists the models each provider offers for its key, marks the one in use, and adds or removes providers. Anthropic, OpenAI, and OpenRouter take an API key; Ollama and LM Studio on this computer take none; and any other server speaking OpenAI's chat completions API joins at the address typed for it, with a key when it asks for one.
- A key goes into VS Code's own password box, never the cloud's view, and VS Code's secret storage keeps it out of the settings and the repository. Removing a provider removes its key. The providers and the model chosen hold for every workspace.
- The assistant reaches the hub as one more MCP client, named for its model, so it wears a badge, lays bands over what it reads, and appears in the Coworkers pane and the hub's log like any agent. Each tool it calls shows in the pane as a row saying what the call was about, with what the tool answered behind a disclosure. It reads and explains, changing no files, and after 24 rounds of tools in one question it stops to let the person ask it to go on. The stop button ends a question, keeping what was said, and the new conversation button starts over. With the hub off, it answers without tools, and the pane says so.
- A flight to a line, as from the Coworkers pane, centers the line in the part of the view that no side pane covers, and framing the cloud leaves room for the Coworkers pane as it does for the others.

### 0.4.2-3

- The cloud shows where agents work. Each agent, named from its client, wears a badge of its initials in a color of its own. The badge flies to the line the agent read, announced, or changed last, with a line saying what it is doing. A read through the hub lays a band over the lines it took in, fading over four minutes.
- A change no person made glows on the lines it changed for a quarter hour, with a mark in the gutter, and a chip at the page's corner counts the lines added and removed. Changes come from edits to open documents that neither typing at the caret, an undo, a save's formatting, nor the cloud made, and from writes to disk that no save in VS Code explains, as when an agent in a terminal edits a file. CodeCloud learns the text of each file an agent reads or announces, so the changed lines are found even for files no editor holds.
- Each change goes to the agent that read or announced its file last, within ten minutes, or else to an unnamed agent, and the chip, the pane, and the `coworkers` tool say the credit is a guess. The hub's log in the CodeCloud output channel names each change and its agent.
- Three tools join the cloud's own, nine in all. `announce_work` shows the person which file the agent works on and what it intends, and a subagent passing its own name appears on its own. `point_out` pins a note to a line, which the person clicks to fly there; agents never move the camera. `coworkers` lists every agent at work with its file, its last read and change, and its intent. The hub's instructions ask agents to announce their work and to prefer `page_details` and `uses_of` to reading whole files.
- The agents button opens the Coworkers pane, which lists the agents with what each is doing and where, their pins, and what they did lately, each a way to fly there, and connects another agent. **Follow** keeps the camera on one agent until the person moves the camera, and Escape stops it. A notice appears when an agent changes a file open in the cloud.
- A shell tab closed within a few seconds of opening, before shell integration started, no longer raises an error in the extension host.

### 0.4.2-2

- The agent hub serves six tools of the cloud's own beside wavescope's. `cloud_overview` gives the codebase's folders, its most important pages, its cycles, and the files that do not parse; `page_details` one page's definitions, dependencies, and tangles; `uses_of` every line using a definition, with its code, read through aliases and refers in Clojure and by name elsewhere; and `path_between` the chain of requires tying two pages. `cloud_view` and `viewer_focus` tell agents what the person's filter shows, where their caret and selection are, which page they lifted, and which pages are on their screen.
- The cloud's view reports what the person is looking at about once a second while it changes, and the hub follows the caret in VS Code's editors as well. wavescope's `get_cursor_context` and `get_cursor_important_positions` read around that caret, in the caret's file unless the agent names another the caret has been in. With no cloud open, the cloud's tools answer from the workspace, read in the background.
- The REPL pane holds tabs, each a REPL with a connection of its own or a shell in a VS Code terminal, added from its + button. A shell tab opens a terminal in the cloud's folder or joins one already open, reads each command's output, exit code, and working folder through VS Code's shell integration, and shows commands typed into VS Code's terminal panel too.
- The pane follows the page last clicked, its prompt naming that page's namespace, and code typed there runs in it. When the REPL lacks that namespace, the file's `ns` form goes first and brings in what it requires, and an unresolved symbol the file defines comes with a note to load the file. Alt+Shift+Enter, or the load button in the pane's header, loads a file after the files of the namespaces it requires, each once, in loading order.
- The pane resizes from any edge or corner and keeps its place and size, and it opens with the first evaluation from a page. Evaluations echo their whole form in the pane, up to twelve lines.
- VS Code's own editor evaluates Clojure files inside a cloud through that cloud's REPL, with commands for the form at the caret, the top-level form, the file, and the file after what it requires. Each result shows after its code until the file changes, the pane echoes the code and follows the file's page, and the keys, Ctrl+Enter, Alt+Enter, Ctrl+Shift+Enter, and Alt+Shift+Enter, stand aside while Calva's keybindings are on.
- nbb runs code wherever its last `ns` form left it, whatever namespace a request names, so CodeCloud moves nbb with an `ns` form before evaluating in another namespace. Another server found doing the same gets a note in the pane and the same treatment from then on.

### 0.4.2-1

- An MCP server, the agent hub, runs inside VS Code and gives AI agents five tools from yogthos's wavescope-mcp, which reads code by its structure at three resolutions. The tools show a file around a line, summarize a range, find the landmarks of a file or the whole workspace, compare a file's structure between git revisions, and score each line's density. wavescope ships inside the extension as one bundled file and runs under VS Code's own Node.
- The hub speaks MCP's Streamable HTTP transport on 127.0.0.1 and accepts only requests carrying its token, a random 256-bit value that VS Code's secret storage keeps. It refuses requests from web pages and paths outside the workspace's folders, and each workspace keeps its port, so connected agents find the hub after VS Code restarts.
- **CodeCloud: Connect an Agent** connects Claude Code by running or copying `claude mcp add`, opencode and Codex by copying an entry for their configuration files, and any other MCP client by copying the URL, the token, or a JSON configuration. VS Code's own agents find the hub by themselves from VS Code 1.101 on.
- The status bar counts the agents present and names them in its tooltip, and the cloud's toolbar gains an agents button that does the same and opens Connect an Agent.
- Three settings place the hub: `codecloud.agents.enabled`, `codecloud.agents.address`, which reaches agents in virtual machines or on other computers, and `codecloud.agents.port`.

## 0.4.1, pre-alpha

### 0.4.1-4

- The inspector minimizes to its header, the page's or folder's name, with a button beside its close button, and a click on the name shows the details again. The choice is remembered.
- While a file is edited, the caret stays. A press anywhere in the cloud, whether it moves the caret, orbits, or lands on the page's name band, leaves the keyboard with the code, and a click on the lifted page off its code leaves the page lifted. With the keyboard elsewhere, in VS Code's editor or on a panel's button, the caret rests faint and steady where typing resumes, and a click on the code takes the keyboard back.
- A click into code stops a camera flight in progress, such as the draw back after zooming out of a file, so the code stays the size it was clicked at. The cloud's first framing no longer overrides a view the viewer has already chosen.

### 0.4.1-3

- The REPL pane, opened with `R` or the toolbar's REPL button, holds a REPL's log and a line to type into, about 350 by 225 pixels, in either sky's colors. Its header drags it and its corner resizes it. Opening it connects to the nREPL server whose `.nrepl-port` or `.shadow-cljs/nrepl.port` file sits in the cloud's folder or a folder above it, and a port typed into it, such as `7888`, connects there. Enter evaluates once the input's brackets and strings close, the arrow keys bring back earlier inputs, and Ctrl+C with nothing selected interrupts.
- While a Clojure file is edited in the cloud, Ctrl+Enter, or Cmd+Enter on macOS, evaluates the selection or the form at the caret, Alt+Enter the top-level form, or inside a `(comment ...)` the form there, and Ctrl+Shift+Enter loads the whole file. Code goes in the namespace its file names, marked with its file and line. Each result shows after the last line of its code, as a value or an error's message, until the file is edited in the cloud.
- The extension speaks nREPL itself, with no other extension needed, and keeps one connection, holding a session of its own, for each open cloud. Closing the cloud closes the session.
- A click on the page being edited keeps the keyboard with the code. It used to move the caret and hand the keys to the cloud, so typing after a second click went nowhere.

### 0.4.1-2

- Each page draws one line to each page it depends on. A C or C++ file that calls a function its header declares and its source defines draws its line to the header, and the use still counts toward the source's definition, its importance, and Most used. Lines into a header or a module interface are dashed, with a legend entry.
- Hidden folds each header, inline file, and module interface that has a partner into that partner: its lines and uses join the partner's, and the partner's measurements count them. A header without a partner, such as a header-only template, holds code found nowhere else and stays.
- Beside sources sets a header next to its source only within one folder, so the public headers under `include/` keep their own folder's cloud while still folding into their sources and counting toward them.
- A row keeps its top left corner while one of its pages is edited, so a growing header pushes its source along instead of covering it.
- Ctrl-click, or Cmd-click on macOS, a name in readable code to fly to its definition: on the page itself, or on the pages it uses, so a C++ call lands on the function's body in its source. When the name could mean several definitions, such as overloads, a menu lists them, and when no page shown defines it, a notice says so. The code tooltip names the key.
- The inspector lists a C or C++ page's neighbors under Uses and Used by, since they include the files reached through headers.

### 0.4.1-1

- A C or C++ header is a page of its own. It still pairs with its source file, the one beside it or the only source of its name in the cloud, and the arrange panel's new Headers choice sets header pages beside their sources, on their own in their folders, or hidden. The choice is remembered for each cloud.
- Beside its source, a header and any inline file of its name sit in a row with the source, declarations first and top edges aligned, on the source's folder cloud. Folders and Relations place each row as one page, and ranked walls rank every page alone.
- A use through a header counts toward the source beside it: calling a function a header declares and its source defines draws a faint line to the source and counts as a use of the source's definition. With headers hidden, these lines join the sources directly. A source's own uses of its header count as none.
- C++ modules are read. Files ending in `.cppm`, `.ixx`, `.mpp`, `.cxxm`, `.ccm`, and `.c++m` are C++. Imports of modules, partitions, and header units become lines, an implementation unit draws a line to its module's interface, and the interface sits beside its implementation as a header sits beside its source. tree-sitter's C++ grammar predates modules, so CodeCloud reads module statements from the tokens and blanks them and `export` before the grammar reads the file, and definitions inside `export` blocks read as usual. `import` and `module` color as keywords.
- The view's state changes route through a table of handlers built from a few shared shapes, in place of two multimethods.

## 0.4.0, pre-alpha

- C and C++ are read in depth. Includes become lines between pages, found beside the including file, in the include folders that `compile_commands.json`, `compile_flags.txt`, `CMakeLists.txt`, Makefiles, and `meson.build` name, in the folders of the cloud file's new `:include-paths`, or at the nearest path ending the same way. System headers count as outside the cloud.
- Definitions come from tree-sitter's C and C++ grammars, shipped with the extension as WebAssembly, and keep the names the code writes, such as `Ring::operator[]` and `TEST(RingTest, Grows)`. Static functions and those in an unnamed namespace are private.
- A header shares a page with its source file: the one beside it, or the only source of its name in the cloud. A file holding `main` keeps its own page, and a `.h` file reads as C++ when its code is C++.
- C and C++ definitions take the same complection measurements as the other languages, with preprocessor conditionals as branches, threads and coroutines as asynchronous work, and `static`, `volatile`, locks, and atomic writes as changes to state.
- C and C++ form one family with a deep magenta in the Language layer, and their files can be edited from the cloud. Raw strings and digit separators lex as C++ writes them.
- The Editor theme colors switch in the arrange panel draws code in the syntax colors, font styles, and bracket pair colors of the editor's theme, with the editor's token and color customizations, in place of CodeCloud's own. Each color moves in lightness only as far as it must to read on the sky. The switch is the new `codecloud.editorColors` setting.
- Reading a codebase takes less time: operators merge and names chain once per file, and a header is lexed a second time only when it may be C++.

## 0.3.3-3, pre-alpha

- Code can be edited on its page in the cloud. Once a page's text is large enough to point into, a click puts the caret there, and typing, selecting by keyboard or pointer, indenting, commenting, undo, and the clipboard work as in an editor. Ctrl+S saves. The pop-up form editor is gone.
- Each change goes straight into the file's document in VS Code, unsaved, so an editor showing the file follows along. A dot after a page's name marks unsaved changes, and the cloud reads unsaved files as they stand, so lines between pages follow the code at each pause in typing.
- While a file is edited, its page grows and shrinks with its lines from its top left corner, and the rest of the cloud holds still until editing stops.
- Ctrl+- zooms out of any file a cloud covers toward the cloud, as Ctrl+Alt+- does in any source file, and after the cloud opens a file the status bar names the key that leads back. Returning to the cloud's tab another way eases the camera back out of the page.
- Folder clouds gather their pages into balls and spread over a rounder bank, with billows all around, so they look round from every side.
- Every folder cloud takes a light tint of its folder's color, a stronger one while Folder is the only color layer, and shading along its billows gives it an edge. Tinted clouds in the arrange panel turns the tint off.
- A twilight sky holds the sunset, with night pages. Pages and panels turn early in any dusk, so an evening under the clock sky never leaves them half gray, and the moon rises once the dusk has passed.
- Tabs in code reach four-column stops in text and minimaps alike.

## 0.3.3-2, pre-alpha

- The legend is a key to what is in view: the layers turned on, then cyclic dependencies, cyclic imports, parse errors, and the kinds of line, each under a short name. The explanatory sentences are gone from the legend, the arrange panel, and the views panel.
- Parse errors are bright red, with a frame that stays at least three pixels wide from afar. Cycles take a deeper red, so the two stay apart.
- Black marks what CodeCloud reads only as text. In the Language layer, C, C++, and the other languages without an adapter share one Unclassified entry, and Importance and Complection color those pages black, since only an adapter could measure them.
- The Length layer runs from pale to deep violet, so red always means a problem.
- Lines between JavaScript and TypeScript count as lines within one language family, as the graph marks them.
- Tooltips count a page's uses among the pages shown, as the inspector does.
- Text and name bands redraw when the editor font or a page's shape changes.
- The host drops an analysis or a configuration read that a newer one has replaced, so quick edits to the cloud file cannot leave the cloud on old settings.
- Commands wait for the first search for cloud files, so a command that activates the extension finds the clouds already in the workspace.
- Path helpers, a page's folder, reference counts, and the Clojure platforms each live in one place.

## 0.3.3-1, pre-alpha

- The views panel turns pages on and off: a box for each language, and a tree of folders and pages where a box marked with a dash holds some hidden pages.
- Hidden pages leave the cloud. The pages still shown are measured among themselves, so uses, dependents, importance, folder colors, and the layout all follow what shows. The inspector counts hidden neighbors, and a dashed chip brings a hidden page back.
- Clicking a dot in the legend or the inspector opens a color chooser for a folder, a language, or the end of a ramp, with swatches that read on both skies, a custom color, and the default. Chosen colors are remembered for each cloud file.
- The interface is set in Recursive, slightly lighter and leaning a little toward monospace. The title keeps Nunito.
- Arriving from the editor at a hidden page shows that page again and leaves the rest of the filter in place.

## 0.3.2-2, pre-alpha

- Night folder clouds stay moonlit blue and lean toward their folder's hue. Warm folders no longer turn pink beside the cycle reds.
- Each page owns its minimap, so none is freed while in use or kept after its page closes, and the highlight cache keeps its most recently used entries.
- Hovering redraws only what changes. Page shapes and labels wait for the layout to change, the tooltip is measured only when its subject changes, and pages at rest no longer recompute their places every frame.
- Pages whose text never arrived ask again after the snapshot changes.
- A file a language adapter fails to read becomes a plain page with a parse error, and the rest of the cloud still analyzes.
- Closing the last panel of a cloud frees its analysis caches.
- Holding the zoom-out key counts every step, so the editor's font returns to its size.
- Shorter docstrings and interface text, and the legend lists its keys as a table.

## 0.3.2, pre-alpha

- Color layers take the place of color schemes. Language, Folder, Dependents, Importance, Complection, and Length each have a checkbox in the arrangement panel, and a page blends the colors of every layer turned on, mixed in Oklab. With every layer off, pages are gray.
- The Folder layer colors a page by the folder its file is in. Folders take hues spaced around the wheel in file tree order, so subfolders follow their parent. The Dependents layer gives a page the folder colors of the pages that use it.
- The cloud file's `:color-layers` adds layers that shade pages by a measurement or color the pages matching patterns.
- The inspector lists what each layer says about a page, and the legend explains each layer turned on.
- The title's totals are a table of pages and lines for each language, opened from **Totals**.
- Pages in a dependency cycle carry ↻ beside their names, and no mix of other colors comes out the red of a cycle.

## 0.3.1, pre-alpha

- Every file of a known language becomes a page. Python, JavaScript, TypeScript, CSS and its Sass and Less dialects, HTML, and shell scripts read in depth, and C, C++, Java, Kotlin, C#, Go, Rust, Ruby, PHP, Lua, R, and Julia show as highlighted pages. A script without an extension counts when its shebang names a known program, and binary files, minified bundles, and files of more than a million characters stay out.
- Each page highlights in its own language, with HTML reading the scripts and style sheets inside it, and shell reading here documents and command substitutions inside strings.
- Imports become lines between pages: Python imports, JavaScript and TypeScript imports, requires, and re-exports, style sheet imports, the scripts, style sheets, and pages HTML loads and links, the scripts shell sources and runs, ClojureScript requires of local JavaScript, Clojure imports of project Java classes, and the scripts a Babashka `shell` call runs. Resolution follows each language's rules, including `tsconfig.json` path aliases, packages of the same repository, Sass partials, and Python source folders, and the inspector lists imports that reach nothing in the cloud.
- A **Language** color scheme gives each language its own hue, the same in every cloud, and draws lines from one language to another heavier. In a cloud of several languages each name band carries a language tag, and the title counts modules in so many languages.
- Import loops that Python, JavaScript, and shell allow show with amber edges and an explanation in the inspector, while Clojure's dependency cycles stay red.
- Python, JavaScript, TypeScript, Sass, and shell definitions are listed, counted, and measured for complection with the same thresholds as Clojure, uses of imported names count toward the definitions they reach, and their top-level statements, rules, and functions can be edited from the cloud.
- The cloud file's new `:languages` key narrows a cloud to some languages, and `:extensions` lists exactly the file types to read. The inspector, tooltips, search, and title use each language's own words.
- The zoom keys and the title bar's cloud button work in every known language's files, the cloud's code takes the font settings of the language being edited, and a new cloud is offered in the nearest folder with a project file of any known language.
- Clojure is read as before, through the same adapter interface as every other language, and a cloud that holds only Clojure analyzes exactly as it did.

## 0.3.0, pre-alpha

- Search lists the matching namespaces under the field, most important first. The arrow keys choose among them, and Enter or a click brings one closer. The field takes focus as soon as `/` opens it, so the first keys typed land in it.
- A `:complection` key in the cloud file sets how much of each measurement a definition may have before it counts, such as `{:lines 40 :branches 8}`.
- Macros are measured by their syntax-quoted templates as written. Before, the expansion of a template counted, which made short macros look deeply nested.
- The title names the arrangement and color scheme whenever they differ from folders colored by folder, and clicking that line opens the arrangement panel.
- **Usual spacing** in the arrangement panel returns the spacing to normal, and `?` opens or closes the legend.
- The legend stays clear of the title.
- The overlay is split into one namespace per panel, page drawing into minimap tables, page text, and pages, and the decision of how solid each page is drawn moved into the presentation layer, where tests cover it.

## 0.2.0

- Arrangements, chosen from the new arrangement panel (`A`). **Folders** sets every folder in a cloud of its own, apart from the others, with pages leaning toward the namespaces they use, and **Relations** places pages by their dependencies alone. Five ranked arrangements line the pages up on a wall by length, functions, uses, dependencies, or complection, each page numbered by its place.
- Complection, which measures how tangled each definition is from its length, branches, nesting, asynchronous operations, changes to state, and anything the cloud file's new `:flags` key names. The inspector lists a namespace's most complected definitions with their reasons, and the command-line summary lists the most complected namespaces.
- Page color by folder family, with tests sharing the hue of the code they test and every page leaning toward the hues of its neighbors, as the new default. Importance and complection are the other color schemes.
- Dependency lines that fade from one page's color to the other's.
- Folder clouds drawn as distinct cumulus, lit from above and tinted toward their folder's hue, shown in the Folders arrangement.
- A spacing control that opens the cloud out or closes it up around the point the camera circles, also on `[` and `]`.
- Pages that can be carried somewhere else with Ctrl-drag or Alt-drag and put back from the right-click menu.
- A sky with clouds across the whole background, a low sun by day, a moon by night, and the occasional flock of birds or airplane.
- The arrangement, color scheme, and spacing are remembered for each cloud file.
- Flagged symbols match however a file's aliases and refers spell them, and nesting counts code forms only, so data literals and binding vectors no longer read as deep code.
- Keys typed right after opening search go into the search box instead of triggering shortcuts, and the framing of the whole cloud leaves room for an open side panel.

## 0.1.0

The first release.

- Namespaces drawn as pages of their own code at the editor's scale, gathered into folder clouds and joined by dependency lines, with importance, cycles, and unparseable files marked by color.
- Cloud files (`*.cld`) that open as clouds and hold `:include`, `:ignore`, `:views`, `:weights`, and `:extensions`, with `:codecloud/config` in `deps.edn` as an alternative.
- Zooming out of the editor into the cloud past a configurable threshold, and scrolling into a page to open its file at the line under the pointer.
- Bringing a page or a whole folder closer with a click, views and personal filters, a names-only mode, search, and a history timeline.
- Editing a top-level form from the cloud, saved through VS Code.
- Day, night, and time-of-day skies.
