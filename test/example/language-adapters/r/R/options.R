#' The options both commands take, each a whole number in a range.
#'
#' @importFrom stats setNames
NULL

`%||%` <- function(value, otherwise) if (is.null(value)) otherwise else value

whole_number <- function(low, high) {
  function(text, flag) {
    number <- if (grepl("^[0-9]+$", text)) as.numeric(text) else NA
    if (is.na(number) || number < low || number > high) {
      refuse(sprintf("%s: expected a whole number from %.0f to %.0f, not '%s'", flag, low, high, text))
    }
    number
  }
}

OPTIONS <- list(
  "--seed" = list(read = whole_number(0, 4294967295), default = 0),
  "--width" = list(read = whole_number(1, 1000), default = 8),
  "--height" = list(read = whole_number(1, 1000), default = 5),
  "--level" = list(read = whole_number(0, 2), default = 0)
)

#' Signals a refusal, which run_command turns into a message and status 2.
refuse <- function(message) stop(structure(class = c("refusal", "error", "condition"), list(message = message, call = NULL)))

#' The options `arguments` give, by name without their dashes, the rest at
#' their defaults, or NULL when they ask for help.
read_options <- function(arguments, known = OPTIONS) {
  given <- list()
  while (length(arguments) > 0) {
    flag <- arguments[1]
    if (flag %in% c("--help", "-h")) return(NULL)
    option <- known[[flag]] %||% refuse(paste("no option", flag))
    if (length(arguments) < 2) refuse(paste(flag, "needs a value"))
    given[[flag]] <- option$read(arguments[2], flag)
    arguments <- arguments[-(1:2)]
  }
  values <- lapply(names(known), \(flag) given[[flag]] %||% known[[flag]]$default)
  setNames(values, sub("^--", "", names(known)))
}
