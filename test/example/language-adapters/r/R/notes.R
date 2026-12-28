#' Field notes left by earlier wanderers, shown under --help.
NULL

.shelf <- new.env()

# Keeps a note, a function of no arguments, under its title.
note <- function(title, write, level = 0) {
  force(write)
  assign(title, function() sprintf("[level %d] %s: %s", level, title, write()), envir = .shelf)
}

note("almond water", function() "Drink it. It tastes of almonds, and the hum grows quieter for a while.")

note("smilers", level = 1, \() r"(Teeth and eyes in the dark. Walk away\nslowly; it moves on every "second" step.)")

# The words below sit in a raw string, where no reader should take them for
# code, its quotes and brackets included.
note("exits", level = 2, function() {
  r"---[Some say the exit hums at another pitch. Some say there is no exit,
  only the walls repeating function(, library(", and <- until ]" ends.]---"
})

lamplight <- function(width = 72) {
  pages <- 0
  function(text) {
    pages <<- pages + 1
    stopifnot(pages <= length(ls(.shelf)))
    strwrap(gsub("\\s+", " ", text), width = width) |> paste(collapse = "\n")
  }
}

epilog <- function() {
  wrap <- lamplight()
  written <- vapply(sort(ls(.shelf)), function(title) wrap(get(title, envir = .shelf)()), "")
  paste(written, collapse = "\n\n") -> all_notes
  all_notes
}
