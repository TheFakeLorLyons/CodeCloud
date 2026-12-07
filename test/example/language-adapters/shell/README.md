# Noclip in Bash

Bash 4.3 or later. macOS keeps Bash 3.2 as `/bin/bash`, and Homebrew installs a newer one.

```sh
bash bin/noclip --seed 7
bash bin/escape.sh --seed 7 --moves ssdddwdsssdwddwwwaaaaas
bash bin/noclip play --seed 7 --moves ssdddwdsssdwddwwwaaaaas
```

| File | Shows |
| --- | --- |
| `bin/noclip` | A script without an extension that sources the libraries with `source` and `.`, and hands `play` to `escape.sh` with `exec` |
| `bin/escape.sh` | A `trap`, and moves read from standard input |
| `lib/rng.sh` | Read-only and integer variables, both ways of defining a function, and results handed back in `REPLY` |
| `lib/maze.sh` | Indexed arrays, negative indices, `unset`, and arithmetic |
| `lib/level.sh` | An associative array, `case`, `printf -v`, pattern substitution, and a function reaching its caller's locals |
| `lib/game.sh` | Slicing a string, and arithmetic's conditional operator |
| `lib/notes.sh` | A quoted here document holding words such as `function`, `source`, and `$(exit)` |
| `lib/options.sh` | Regular expression tests, assigning a variable named at run time, and `${name^^}` |
