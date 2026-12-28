#!/usr/bin/env Rscript
# Prints a level: Rscript bin/noclip.R --seed 7 --width 8 --height 5 --level 0

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
root <- dirname(dirname(normalizePath(script)))

# Each file of the package, in the order R itself would load them.
for (file in list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)) source(file)

quit(status = noclip_main())
