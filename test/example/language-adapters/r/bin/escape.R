#!/usr/bin/env Rscript
# Plays a level: Rscript bin/escape.R --seed 7 --moves ddssa

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
root <- dirname(dirname(normalizePath(script)))

# Only the files an escape needs, each named.
source(file.path(root, "R", "rng.R"))
source(file.path(root, "R", "maze.R"))
source(file.path(root, "R", "level.R"))
source(file.path(root, "R", "smiler.R"))
source(file.path(root, "R", "game.R"))
source(file.path(root, "R", "notes.R"))
source(file.path(root, "R", "options.R"))
source(file.path(root, "R", "cli.R"))

quit(status = escape_main())
