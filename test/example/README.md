# Examples

`language-adapters/` holds one example for each of CodeCloud's language adapters, each the same two programs about the Backrooms, so the languages can be read side by side. `noclip` prints a level of the Backrooms generated from a seed, and `escape` plays a level with moves typed as letters. Each example reaches for as much of its language as a program this size can use, including the constructs a reader most easily misreads, such as code-like text inside strings, comments, and here documents.

The `language-adapters` job of the end-to-end suite runs every example whose toolchain the machine has, holds what each prints against `test/e2e/goldens/noclip`, plays the same escapes on the HTML page in Chromium, and holds the analyzer's reading of every example against `test/e2e/goldens/language-adapters`.

| Folder | Language | Runs with |
| --- | --- | --- |
| [`python`](language-adapters/python) | Python 3.12 or later | `python3 noclip.py --seed 7` |
| [`javascript`](language-adapters/javascript) | JavaScript on Node 20 or later | `node bin/noclip.mjs --seed 7` |
| [`typescript`](language-adapters/typescript) | TypeScript on Node 22.7 or later | `node --experimental-transform-types src/cli/noclip.ts --seed 7` |
| [`clojure`](language-adapters/clojure) | Clojure and ClojureScript | `clojure -M:noclip --seed 7`, or `npx nbb -cp src -m backrooms.noclip --seed 7` |
| [`shell`](language-adapters/shell) | Bash 4.3 or later | `bash bin/noclip --seed 7` |
| [`r`](language-adapters/r) | R 4.1 or later | `Rscript bin/noclip.R --seed 7` |
| [`rust`](language-adapters/rust) | Rust 1.66 or later | `cargo run --bin noclip -- --seed 7` |
| [`java`](language-adapters/java) | Java 21 or later | `javac -d build $(find src -name '*.java')`, then `java -cp build backrooms.cli.Noclip --seed 7` |
| [`c`](language-adapters/c) | C11 | `make`, then `build/noclip --seed 7` |
| [`cpp`](language-adapters/cpp) | C++20 | `cmake -B build && cmake --build build`, then `build/backrooms noclip --seed 7` |
| [`html`](language-adapters/html) | HTML, with its scripts and styles | `index.html?seed=7`, served over HTTP |
| [`css`](language-adapters/css) | CSS, SCSS, Sass, and Less | `sass` and `lessc`, which compile the three preprocessed flavors to the same rules |

Each folder's README lists its files and what they show.

## The programs

Every runnable example follows this description exactly, so one seed draws one level everywhere. A new example that prints the reference runs in `test/e2e/goldens/noclip` and keeps the options below joins the `runnable` table in `test/e2e/drivers/language_adapters.cljs`.

### Random numbers

The examples draw from Xorshift32, with all arithmetic on unsigned 32-bit numbers.

```text
state      = seed XOR 0x9E3779B9, or 1 when that is 0
next()     : x ^= x << 13; x ^= x >> 17; x ^= x << 5; state = x; return x
below(n)   = next() mod n
choice(xs) = xs[below(length of xs)]
```

### The maze

A level is a grid of `width` by `height` cells, numbered row by row from 0 at the top left, so cell `y * width + x` sits at column `x` of row `y`. Each cell keeps its open sides as bits, north 1, east 2, south 4, and west 8, and every walk, draw, and search takes the sides in that order.

Carving starts a trail at cell 0, marked visited. While the trail has cells, the carver looks from its last cell toward that cell's unvisited neighbors, in side order. It drops a cell without any from the trail, and otherwise opens the passage toward `choice(neighbors)`, marks that neighbor visited, and adds it to the trail. Then `max(1, width * height / 6)` times, rounding down, the carver draws a cell with `below(width * height)` and a side with `below(4)` and opens that passage when the cell has a neighbor on that side, joining corridors into rooms.

### The level

Distances count the steps of a breadth-first search through open passages, in side order. The exit sits on the cell farthest from cell 0, the lowest-numbered one on a tie. The level then scatters `max(1, width * height / 10)` pieces of almond water, drawing cells with `below(width * height)` and keeping each draw that falls on neither cell 0, the exit, nor water already placed. Last, the smiler waits on `choice(candidates)`, the candidates being the cells, in order, at least `(farthest + 1) / 2` steps from cell 0, rounding down, that hold neither the exit nor water. A level without candidates has no smiler.

| Level | Title | Wall | Floor | Sanity |
| --- | --- | --- | --- | --- |
| 0 | The Lobby | `#` | `.` | 10 |
| 1 | Habitable Zone | `%` | `,` | 8 |
| 2 | Pipe Dreams | `=` | `:` | 6 |

The map has `2 * height + 1` rows of `2 * width + 1` characters, each a wall at first. Cell `(x, y)` draws at column `2x + 1` of row `2y + 1`, an open east side puts floor at column `2x + 2` of that row, and an open south side puts floor at column `2x + 1` of row `2y + 2`. A cell shows `@` for the wanderer, else `S` for the smiler, else `E` for the exit, else `~` for almond water, else the level's floor.

`noclip` prints `Level {number}: {title}, seed {seed}, {width} by {height}`, the map with the wanderer on cell 0, and `The exit is {steps} steps away. Almond water: {count}. The smiler is {lurking or absent}.`

### The escape

`escape` prints the same first line and map, a line for each turn and one for how the escape ended, and the map again. Its moves come from `--moves`, or from standard input without it, and only the letters `w`, `a`, `s`, `d`, and `x` count. Each of them takes a turn in these steps.

1. The turn count rises by one.
2. `w`, `a`, `s`, and `d` walk north, west, south, and east through an open passage, which the turn reports as `to`, or stay against a wall, `stays at`; `x` waits, `waits at`.
3. Almond water where the wanderer stands is drunk, raising sanity by 4, up to the level's sanity, and noted as `drank almond water`.
4. Sanity falls by 1.
5. When the level has a smiler, on even turns it steps to the first neighbor, in side order and through an open passage, one step nearer the wanderer, and every turn notes `smiler {steps} away`.
6. The turn prints `turn {turn}: {letter} {verb} {x},{y}; sanity {sanity}`, each note following after `; `.

The escape ends at the first turn on which the wanderer reaches the exit, printing `You noclip through the exit into Level {number + 1} after {turn} turns.`, meets the smiler, printing `The smiler grins. Caught on turn {turn}.`, or runs out of sanity, at 0 or below, printing `The hum drowns out your thoughts. Lost on turn {turn}.`, in that order of precedence when a turn brings more than one. Moves that run out first end it with `Still wandering after {turn} turns.`

### Options

| Option | Takes | Default |
| --- | --- | --- |
| `--seed` | A whole number from 0 to 4294967295 | 0 |
| `--width`, `--height` | A whole number from 1 to 1000 | 8 and 5 |
| `--level` | 0, 1, or 2 | 0 |
| `--moves` | Any text, and only for `escape` | Standard input |
| `--help`, `-h` | Nothing; prints the usage and the field notes, then exits with status 0 | |

Any other option, an option without its value, or a value out of range ends the program with status 2 after one message on standard error, printing nothing on standard output.
