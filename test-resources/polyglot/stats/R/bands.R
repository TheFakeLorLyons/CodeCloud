# The bands of a recording, in hertz.
bands <- list(theta = c(4, 8), alpha = c(8, 13))

`%||%` <- function(given, fallback) if (is.null(given)) fallback else given

band_of <- function(name) {
  bands[[name]] %||% c(1, 40)
}
