# Noclip in C

C11, built with `make` or any C compiler.

```sh
make
build/noclip --seed 7
build/escape --seed 7 --moves ssdddwdsssdwddwwwaaaaas
```

| File | Shows |
| --- | --- |
| `Makefile` | Two programs from one library of sources |
| `include/backrooms/*.h` | Include guards and a `#pragma once`, an X-macro table, a flexible array member, and `static inline` functions |
| `src/rng.c` | A compound literal, `assert`, and a draft of a function that `#if 0` leaves out |
| `src/maze.c` | Designated initializers, and a `goto` that frees on failure |
| `src/level.c` | The X-macro expanded into a table, and `_Static_assert` |
| `src/game.c` | A table of function pointers, a variadic function, and a `switch` over an enum |
| `src/options.c` | Stringizing and string concatenation in a macro, a comment opener inside a string, and a table of pointers into a struct |
| `src/noclip.c`, `src/escape.c` | The two `main` functions |

Structs share their tags with variables, as `struct options` and `options` do, since C keeps tags and variables in separate name spaces.
