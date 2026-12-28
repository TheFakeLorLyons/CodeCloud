# Noclip in R

R 4.1 or later, with only the packages R comes with. Its tests need `testthat`.

```sh
Rscript bin/noclip.R --seed 7
Rscript bin/escape.R --seed 7 --moves ssdddwdsssdwddwwwaaaaas
R CMD INSTALL . && Rscript -e 'backrooms::noclip_main(c("--seed", "2026", "--level", "1"))'
```

| File | Shows |
| --- | --- |
| `bin/noclip.R` | A script with a shebang that lists the package's folder and sources each file in it |
| `bin/escape.R` | The same by `source(file.path(...))`, one file at a time |
| `DESCRIPTION`, `NAMESPACE` | A package, whose files use one another's names without a word about it |
| `R/rng.R` | A reference class with a method added after it, `<<-`, two assignments on a line, and an operator of its own, `%xor%` |
| `R/maze.R` | An S4 class with a validity check, generics, methods, and a replacement function, `passages(maze, cell) <- side`; lambdas, `repeat`, and `next` |
| `R/level.R` | S3 classes and their `format`, `summary`, and `print` methods, `if` as a value over several lines, and the pipe |
| `R/smiler.R` | A function given to `Find` |
| `R/game.R` | An environment whose fields change in place, `local`, and `with` |
| `R/notes.R` | A registry filled by calls, a closure that counts, a trailing `->`, and raw strings full of code |
| `R/options.R` | `%\|\|%`, functions that make functions, and a condition of its own |
| `R/cli.R` | `tryCatch` with a handler for that condition, and `do.call` by name |
| `tests/` | `testthat` tests that share a helper file, in both of its styles |
