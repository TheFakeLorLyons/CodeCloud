#' The two commands: noclip prints a level, escape plays one.
NULL

usage <- function(command, about, known) {
  flags <- paste0("[", names(known), " ", toupper(sub("^--", "", names(known))), "]", collapse = " ")
  paste0("usage: ", command, " [--help] ", flags, "\n\n", about, "\n\n", epilog())
}

#' Runs a command's `body` with the options in `arguments`, and gives the
#' status to exit with.
run_command <- function(command, about, arguments, body, known = OPTIONS) {
  tryCatch({
    options <- read_options(arguments, known)
    if (is.null(options)) writeLines(usage(command, about, known)) else body(options)
    0
  }, refusal = function(refused) {
    message(command, ": ", conditionMessage(refused))
    2
  })
}

level_from <- function(options) {
  do.call("generate_level", c(options[c("seed", "width", "height")], number = options$level))
}

#' @export
noclip_main <- function(arguments = commandArgs(trailingOnly = TRUE)) {
  run_command("noclip", "Prints a level of the Backrooms.", arguments, function(options) print(level_from(options)))
}

#' @export
escape_main <- function(arguments = commandArgs(trailingOnly = TRUE)) {
  any_text <- list(read = function(text, flag) text, default = NULL)
  run_command("escape", "Walks a level of the Backrooms toward its exit.", arguments, known = c(OPTIONS, "--moves" = list(any_text)),
    body = function(options) {
      escape <- new_escape(level_from(options))
      writeLines(c(banner(escape$level), draw_escape(escape)))
      moves <- options$moves %||% readLines(file("stdin"), warn = FALSE)
      writeLines(c(play(escape, moves), draw_escape(escape)))
    })
}
