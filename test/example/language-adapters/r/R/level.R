#' A level of the Backrooms: its theme, its exit, the almond water lying
#' about, and where the smiler waits, drawn as text. Themes and levels are
#' S3 objects, lists with a class.
NULL

theme <- function(number, title, wall, floor, sanity) {
  structure(list(number = number, title = title, wall = wall, floor = floor, sanity = sanity), class = "theme")
}

THEMES <- list(
  theme(0, "The Lobby", "#", ".", 10),
  theme(1, "Habitable Zone", "%", ",", 8),
  theme(2, "Pipe Dreams", "=", ":", 6)
)

GLYPHS <- c(player = "@", smiler = "S", exit = "E", water = "~")

format.theme <- function(x, ...) sprintf("Level %d: %s", x$number, x$title)

scatter_water <- function(count, cells, exit, rng) {
  water <- numeric()
  while (length(water) < count) {
    cell <- rng$below(cells)
    if (!(cell %in% c(START, exit, water))) water <- c(water, cell)
  }
  water
}

#' Draws the level that `seed` stands for.
#' @export
generate_level <- function(seed, width = 8, height = 5, number = 0) {
  rng <- Xorshift32$new()$seeded(seed)
  maze <- carve(width, height, rng)
  from_start <- distances(maze, START)
  # which.max gives the first of equals, the lowest-numbered cell.
  exit <- which.max(from_start) - 1
  water <- scatter_water(max(1, size(maze) %/% 10), size(maze), exit, rng)
  threshold <- (max(from_start) + 1) %/% 2
  candidates <- setdiff(which(from_start >= threshold) - 1, c(exit, water))
  smiler <- if (length(candidates) > 0) rng$choice(candidates)
  structure(
    list(theme = THEMES[[number + 1]], seed = seed, maze = maze, exit = exit, water = water, smiler = smiler),
    class = "level"
  )
}

banner <- function(level) {
  sprintf("%s, seed %.0f, %.0f by %.0f", format(level$theme), level$seed, level$maze@width, level$maze@height)
}

#' The map as lines of text, with the player and smiler where they stand
#' and the almond water still lying about.
draw_map <- function(level, player = START, smiler = level$smiler, water = level$water) {
  maze <- level$maze
  theme <- level$theme
  rows <- matrix(theme$wall, nrow = 2 * maze@height + 1, ncol = 2 * maze@width + 1)
  for (cell in seq_len(size(maze)) - 1) {
    at <- 2 * position(maze, cell) + 2
    glyph <- if (cell == player) "player" else if (cell %in% smiler) "smiler" else
      if (cell == level$exit) "exit" else if (cell %in% water) "water"
    rows[at[["y"]], at[["x"]]] <- if (is.null(glyph)) theme$floor else GLYPHS[[glyph]]
    open <- maze@passages[cell + 1]
    if (bitwAnd(open, SIDES[["east"]])) rows[at[["y"]], at[["x"]] + 1] <- theme$floor
    if (bitwAnd(open, SIDES[["south"]])) rows[at[["y"]] + 1, at[["x"]]] <- theme$floor
  }
  apply(rows, 1, paste, collapse = "")
}

#' @export
summary.level <- function(object, ...) {
  steps <- distances(object$maze, START)[object$exit + 1]
  mood <- if (is.null(object$smiler)) "absent" else "lurking"
  sprintf("The exit is %.0f steps away. Almond water: %d. The smiler is %s.", steps, length(object$water), mood)
}

#' @export
print.level <- function(x, ...) {
  c(banner(x), draw_map(x), summary(x)) |> writeLines()
  invisible(x)
}
