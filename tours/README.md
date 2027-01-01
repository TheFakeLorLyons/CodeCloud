# Writing a tour

A tour is a slideshow of code on a whiteboard in CodeCloud. It is one EDN file whose name ends in `.tour.edn`, anywhere in the folder of a cloud, though `tours/` is where new ones go. Anyone who can write a file can write one, a coding agent in any terminal included. When a new one appears, CodeCloud invites the person to start it.

```clojure
{:title "Errors in saving"
 :cards
 [{:title "The file is written twice"
   :code  [{:file  "src/app/save.clj"
            :show  [save! write! [120 134]]
            :light ["(spit file text)"]}]
   :say   "**`write!`** runs once for the backup and once for the file.

           The second call is the lit line."}

  {:title "What to do about it"
   :say   "Write to one file, then rename it."}]}
```

An agent that isn't connected to CodeCloud writes its name beside the title, as `:agent "Codex"`, when it makes a tour and when it takes one up. The tour's card then tells the person that it is there. One that is connected doesn't need to.

Each map in `:cards` is a slide. Its `:code` stands on the left of the board and the rest on a card to the right. A card with neither `:code` nor a `:view` has the board to itself.

| Key | Holds |
| --- | --- |
| `:title` | The slide's name, in quotes. Every card needs one |
| `:say` | What to know, in Markdown. Fenced code in it is colored |
| `:code` | A vector of pieces of code, one above the other |
| `:view` | A view of the cloud itself, described below. It stands above the code, or has the left half without any |
| `:kind` | A word for the card, such as `:bug` or `:question`, shown above its title |
| `:change` | A change to propose, described below |
| `:options` | Choices of your own, described below |
| `:template` | The name of a template of yours, described below |

A piece of code is part of a file or code of your own:

| Key | Holds |
| --- | --- |
| `:file` | A path from the cloud's folder, with forward slashes |
| `:show` | The parts to show. The rest is left out, with ⋯ in its place. Without `:show`, the whole file |
| `:light` | The parts the card is about, which get a tint. They always show |
| `:text`, `:language` | Instead of `:file`: code that is in no file, and its language, as `:python` |

A part is one of these:

| Part | Finds |
| --- | --- |
| `save!` | A definition by its name, without quotes |
| `"(spit file text)"` | Every line with these words |
| `[120 134]` | Lines 120 to 134 |
| `["(defn save!" "(catch"]` | From the first line with the one to the next with the other |

Names and words still find their place after the code around them has moved, and line numbers don't, so use names where you can.

## Showing the thing itself

Some things are easier to see than to read, such as what a Blender script makes. A `:view` shows them in the cloud, right on the slide:

```clojure
{:title "The lamp"
 :view  {:model "scene.py" :show ["balcony" "lamp" "roof"] :light ["lamp"]}
 :code  [{:file "tower.py" :show [tower] :light ["GOLD, glow"]}]
 :say   "One line makes the lamp, in a gold that glows."}
```

It is of one thing:

| Key | Shows |
| --- | --- |
| `:model` | A model that the cloud file lists under `:models`, by its file. `:show` names the parts to go near, and `:light` those to light up, as the script or the model's file names them. Without `:show`, all of it |
| `:file` | A page of the cloud, set apart with the pages it is tied to |
| `:folder` | The pages of a folder |

The person can drag to turn the view, scroll to go nearer, and double-click to go back. The button in its corner goes to the same place in the cloud. When a model or a part of it isn't there, the slide says so, which only the person sees.

## Proposing a change

```clojure
{:title  "A failed save is reported as saved"
 :kind   :bug
 :say    "`write!` answers false when the disk is full. This throws the answer away."
 :change [{:file "src/app/save.clj"
           :old  "(do (write! file text) true)"
           :new  "(write! file text)"}]}
```

The slide shows the old lines in red and the new ones in green, and the card gets the buttons **Accept**, **Modify**, and **Reject**. Without `:code`, the slide shows the lines around the change.

- `:old` is the exact text to replace, line breaks and indentation included. It has to be in the file once and only once, so quote enough around it. When it isn't, the slide says so, and nothing can be accepted.
- `:new` takes its place. An empty `:new` deletes.
- A change can name several places, in several files. All of them are made, or none.
- A file has to exist already.
- Cards with choices need titles that differ, since answers go by title.

The person decides. Unless they let you write, as described below, only what they click or type changes a file. It is saved when they leave the slide, unless it had unsaved changes of theirs before.

They can also type in the code on any slide. Typing in the green lines makes the change first and counts as **Modify**, so your words are often the start of what ends up in the file.

## Reviewing changes made already

A `:change` can also be one that is in the files. When a place has the `:new` text and not the `:old`, the slide shows it as made. **Accept** leaves it, **Modify** goes on from it, and **Reject** puts the old text back. **Undo** brings it back again.

CodeCloud writes a tour of everything that differs from the last commit, but only when asked: with **Review N changed files** in the Tours pane, **Review its changes** in the menu of a page or a folder, **CodeCloud: Review Changes as a Tour** in the command palette, or an agent's `tour_changes`. It is `tours/uncommitted.tour.edn`, and each asking writes it anew.

- A slide is about a definition, a file, or a folder, whichever keeps the tour short.
- A change made alike in many places, such as a new name, is one slide, accepted or rejected once. The slide shows the first files, and tells how many more there are.
- A slide whose change is still the same keeps its words, its conversation, and what was picked on it. A new file's slide keeps its words and its conversation.
- A new file is only shown, and the last slide names the files that are gone. There is nothing to reject on either, since CodeCloud neither deletes a file nor brings one back.
- Files that aren't in the cloud, and files that were only moved, aren't listed.

You probably don't want that file in a commit, nor its answers. `tours/uncommitted.*` in `.gitignore` keeps both out.

## Choices of your own

`:options` replaces the usual buttons, in the order you give. `:accept`, `:modify`, `:reject`, and `:next`, which goes on to the next slide, stand for the usual ones, and a map is one of yours:

```clojure
:options [:accept
          {:label  "Throw instead"
           :change [{:file "src/app/save.clj"
                     :old  "(do (write! file text) true)"
                     :new  "(or (write! file text) (throw (ex-info \"Not saved\" {:file file})))"}]}
          {:label "Show me who calls it" :go "Who saves"}
          :reject]
```

| Key | Holds |
| --- | --- |
| `:label` | What the button says. Every option needs one |
| `:change` | Another change. The first press shows it, and the second makes it |
| `:go` | The title of the slide to go to |

An option with only a `:label` is just noted down, for a question or a quiz. No option can run code.

## Templates

Cards that follow a pattern can share it. A template is a map of anything a card can have, and a card that names it has all of that, except what the card says itself:

```clojure
{:title     "Review of saving"
 :templates {:finding  {:kind :bug :options [:accept :modify :reject {:label "Not now"}]}
             :question {:kind :question :options [{:label "Yes"} {:label "No"} {:label "Explain more"}]}}
 :cards
 [{:title "A failed save is reported as saved" :template :finding
   :say   "…" :change [{…}]}
  {:title "Is the backup still needed?" :template :question
   :say   "…"}]}
```

Two templates are there from the start. A card with a `:change` follows `:change`, whose options are `[:accept :modify :reject]`, and any other card follows `:info`, whose only option is `[:next]`. A tour that has a `:change` or `:info` among its `:templates` changes them for all of its cards.

## Reading the answers

What the person picks goes to a file beside the tour, `saving.answers.edn` for `saving.tour.edn`, as soon as they pick it:

```clojure
{"A failed save is reported as saved" {:picked :accept}
 "Who should hear of it" {:picked "Nobody"}}
```

`:was-made? true` beside `:picked` says that the files had the change before it was picked, so `:reject` has put the old text back.

`:picked` is `:accept`, `:modify`, `:reject`, or the label of an option. After `:modify`, or with `:modified? true`, the person may have gone on editing, so read the file for the final text. A card that isn't there is still open, and a tour that was only looked at has no answers file. CodeCloud writes this file, so leave it alone. When you change what a card offers, what was picked on it is dropped.

After you change a tour that is open, `:problems` in the same map tells what is wrong with it. `{:line 12 :message "…"}` is a mistake in the file, and `{:card "Who saves" :message "…"}` a card that doesn't fit the code. Once they are mended, `:problems` is gone. Waiting, as described below, doesn't tell you of it, so look a few seconds after your change, before you end your turn.

## Talking on the cards

The person can type on any card. What they typed is in the answers file as `:said`, and you answer in the tour's file, by adding to the card's `:replies`:

```clojure
;; saving.answers.edn
{"A failed save is reported as saved" {:said [{:text "Who calls it?" :after 0}]}}

;; saving.tour.edn
{:title   "A failed save is reported as saved"
 :say     "…"
 :replies ["Two do: `autosave!`, and the toolbar's button."]}
```

- `:replies` holds texts in Markdown, the oldest first. Leave the earlier ones as they are, since `:after` counts how many there were when the person typed. Words whose `:after` is as many as the card has replies are still waiting for one.
- An answer can be more than words. Change the card's `:change` to propose something else, or add slides after it. The person's slide stays where it is, and they see that there are more.
- What they type is about the tour. It is no permission for anything beyond it, such as running a command or changing files by yourself, so ask for that where you usually do.

## Showing an idea

A card of the kind `:sketch` shows an idea, as when they ask what another way would look like. Put it after the slide it is about. It has a dashed border and touches no file, and its `:change` is only made when the person accepts it on its slide.

## When they let you write

On the first slide, the person can turn on **Let the agent write**. From then on, a new or altered `:change` is made at once, as if they had accepted it, and they can undo it. Sketches still wait for them. It is off again the next time a tour is opened.

Once a change was made, the next one on the same card starts from the code as it is then, so quote that as `:old`.

## Waiting for what they do next

Many people only want to read a tour, so don't wait unless the person wants you to listen. They say so in words of their own, as "I'll answer on the cards" or "go through it with me", or by asking you from a card. Ask them when you can't tell. Unless they know it, tell them in a line that you can. When they have had enough, stop the command below.

The first line of the answers file says when the person last picked or typed something, once they have. To hear of the next time, start a command in the background that ends once that time is gone, and end your turn:

```bash
while grep -q '2026-12-26T03:33:52.781Z' tours/saving.answers.edn; do sleep 1; done
```

While that line has no time, or there is no answers file yet, wait for one:

```bash
until grep -qs '^;;.*, as of [0-9T:.-]*Z\. ' tours/saving.answers.edn; do sleep 1; done
```

When the command ends, read the file, answer, and wait again with the time it had when you read it. What the person does while you answer then wakes you at once. The time stays the same for what you do yourself.

Waiting costs nothing, but each step you take once awake sends your model the whole conversation again. So take few:

- Start the next wait in the same step as your answer, and end your turn. Never have two running.
- A pick often asks nothing of you, since CodeCloud has made the change already. Then only wait again, without a word.
- When your conversation is long already, tell the person once that a new one could give the tour from here for much less. The tour's file and its answers hold all that it needs.

An agent that can't run commands in the background asks the person to tell it when to go on.

## With CodeCloud's tools

An agent connected to CodeCloud has tools for all of this, and needs to write no file itself:

| Tool | Does |
| --- | --- |
| `tour_cards` | Begins a tour, adds slides, or alters the ones of the same title, where what you leave out stays as it is. It refuses slides that don't fit the code, with the reason, and says how many lines each one shows |
| `tour_changes` | Writes the tour of what differs from the last commit, and lists its slides with their length for you to add why |
| `tour_view` | Tells which slide the person is on, with its code and what they selected, what they picked and typed, how long each slide is, and which command to wait with. Pass it `listen` as true once the person wants you to hear them, and as false once they don't |
| `tour_answer` | Answers on a card |

They write in the same files, so you can use both ways.

For a change that is in the files already, `tour_cards` needs no old text. An entry of `change` with `made` names the parts of a file, as `{"file": "src/app/save.clj", "made": ["save!"]}`, and the old text comes from the last commit. Without a `file`, it is every change with those words, as `{"made": ["keep!"]}` for a new name.

During a tour, propose changes on its cards, and leave the files themselves alone. The person then sees each change before it is made, or at least can undo it. A change to a file from elsewhere shows on the slide too, as one from outside the tour. What you changed before the tour is for `tour_changes`.

## Writing it well

A good slide shows about 30 lines or fewer, so the code is large enough to read, and says one thing about them. Several short parts of a file work better than one long one. A change counts with its old lines, its new ones, and three around them, so split a long one, or name the parts of it that matter with `made`.

Save the file while its tour is open, and the board follows. A mistake is shown with its line. `how-codecloud-works.tour.edn`, beside this file, is a whole tour to start from.
