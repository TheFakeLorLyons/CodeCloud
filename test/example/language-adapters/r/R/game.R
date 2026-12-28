#' Escape: walking a level to its exit before the hum or the smiler catches
#' up. Each move is a letter, w a s d to walk and x to wait.
NULL

MOVES <- c(w = "north", a = "west", s = "south", d = "east")
WAIT <- "x"
WATER_RESTORES <- 4

#' An escape as an environment, whose fields change in place as it is
#' played.
#' @export
new_escape <- function(level) {
  escape <- new.env()
  local({
    player <- START
    turn <- 0
    sanity <- level$theme$sanity
    water <- level$water
    smiler <- level$smiler
  }, envir = escape)
  escape$level <- level
  structure(escape, class = "escape")
}

draw_escape <- function(escape) with(escape, draw_map(level, player, smiler, water))

# What a turn ends with, or NULL when the escape goes on.
ending <- function(escape) {
  if (escape$player == escape$level$exit) {
    sprintf("You noclip through the exit into Level %.0f after %.0f turns.", escape$level$theme$number + 1, escape$turn)
  } else if (identical(escape$smiler, escape$player)) {
    sprintf("The smiler grins. Caught on turn %.0f.", escape$turn)
  } else if (escape$sanity <= 0) {
    sprintf("The hum drowns out your thoughts. Lost on turn %.0f.", escape$turn)
  }
}

take_turn <- function(escape, move) {
  maze <- escape$level$maze
  escape$turn <- escape$turn + 1
  target <- if (move != WAIT) through(maze, escape$player, SIDES[[MOVES[[move]]]])
  verb <- if (is.null(target)) "waits at" else if (is.na(target)) "stays at" else {
    escape$player <- target
    "to"
  }
  notes <- character()
  if (escape$player %in% escape$water) {
    escape$water <- setdiff(escape$water, escape$player)
    escape$sanity <- min(escape$level$theme$sanity, escape$sanity + WATER_RESTORES)
    notes <- "drank almond water"
  }
  escape$sanity <- escape$sanity - 1
  if (!is.null(escape$smiler)) {
    if (escape$turn %% 2 == 0) escape$smiler <- stalk(maze, escape$smiler, escape$player)
    away <- distances(maze, escape$player)[escape$smiler + 1]
    notes <- c(notes, sprintf("smiler %.0f away", away))
  }
  at <- position(maze, escape$player)
  paste(c(sprintf("turn %.0f: %s %s %.0f,%.0f", escape$turn, move, verb, at[["x"]], at[["y"]]),
          sprintf("sanity %.0f", escape$sanity), notes), collapse = "; ")
}

#' A line for each turn taken, then how the escape ended.
#' @export
play <- function(escape, moves) {
  letters <- strsplit(paste(moves, collapse = ""), "")[[1]]
  letters <- letters[letters %in% c(names(MOVES), WAIT)]
  lines <- character()
  for (move in letters) {
    lines <- c(lines, take_turn(escape, move))
    ended <- ending(escape)
    if (!is.null(ended)) return(c(lines, ended))
  }
  c(lines, sprintf("Still wandering after %.0f turns.", escape$turn))
}
