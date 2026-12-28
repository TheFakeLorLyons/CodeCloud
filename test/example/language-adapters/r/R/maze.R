#' The corridors: a grid of cells carved into a maze by a walk that backs up
#' at dead ends, then opened into rooms. Cells count from 0, as in every
#' other example, and R's vectors from 1, so a cell's place is `cell + 1`.
#'
#' @importFrom methods new setClass setGeneric setMethod setValidity
NULL

START <- 0

# Every walk, draw, and search goes north, east, south, west, in that order.
SIDES <- c(north = 1L, east = 2L, south = 4L, west = 8L)
STEPS <- data.frame(side = unname(SIDES), dx = c(0, 1, 0, -1), dy = c(-1, 0, 1, 0), row.names = names(SIDES))

setClass("Maze", representation(width = "numeric", height = "numeric", passages = "integer"))

setValidity("Maze", function(object) {
  if (length(object@passages) == object@width * object@height) TRUE else "a maze needs passages for every cell"
})

setGeneric("size", function(maze) standardGeneric("size"))
setMethod("size", "Maze", function(maze) maze@width * maze@height)

setGeneric("passages<-", function(maze, cell, value) standardGeneric("passages<-"))
setMethod("passages<-", "Maze", function(maze, cell, value) {
  maze@passages[cell + 1] <- bitwOr(maze@passages[cell + 1], value)
  maze
})

setMethod("show", "Maze", function(object) {
  cat("<Maze of ", object@width, " by ", object@height, ">\n", sep = "")
})

# Two places along the four bits, wrapping around.
opposite <- function(side) bitwAnd(bitwOr(bitwShiftL(side, 2), bitwShiftR(side, 2)), 15L)

position <- function(maze, cell) c(x = cell %% maze@width, y = cell %/% maze@width)

#' The cell beyond a side, NA past the grid's edge.
neighbor <- function(maze, cell, side) {
  step <- STEPS[STEPS$side == side, ]
  x <- cell %% maze@width + step$dx
  y <- cell %/% maze@width + step$dy
  if (x >= 0 && x < maze@width && y >= 0 && y < maze@height) y * maze@width + x else NA
}

neighbors <- function(maze, cell) {
  found <- vapply(SIDES, \(side) as.numeric(neighbor(maze, cell, side)), numeric(1))
  found[!is.na(found)]
}

open_passage <- function(maze, cell, side) {
  other <- neighbor(maze, cell, side)
  passages(maze, cell) <- side
  passages(maze, other) <- opposite(side)
  maze
}

#' The cell beyond `side` when a passage leads there, else NA.
through <- function(maze, cell, side) {
  if (bitwAnd(maze@passages[cell + 1], side) == 0) return(NA)
  neighbor(maze, cell, side)
}

exits <- function(maze, cell) {
  Filter(\(other) !is.na(other), vapply(SIDES, function(side) as.numeric(through(maze, cell, side)), 0))
}

#' Steps from `origin` to every cell, by a breadth-first search.
#' @export
distances <- function(maze, origin) {
  found <- rep(-1, size(maze))
  found[origin + 1] <- 0
  queue <- origin
  while (length(queue) > 0) {
    cell <- queue[1]
    queue <- queue[-1]
    fresh <- exits(maze, cell)
    fresh <- fresh[found[fresh + 1] < 0]
    found[fresh + 1] <- found[cell + 1] + 1
    queue <- c(queue, fresh)
  }
  found
}

#' @export
carve <- function(width, height, rng) {
  maze <- new("Maze", width = width, height = height, passages = integer(width * height))
  visited <- logical(size(maze)); visited[START + 1] <- TRUE
  trail <- START
  repeat {
    if (length(trail) == 0) break
    current <- trail[length(trail)]
    options <- neighbors(maze, current)
    options <- options[!visited[options + 1]]
    if (length(options) == 0) {
      trail <- trail[-length(trail)]
      next
    }
    side <- rng$choice(names(options))
    maze <- open_passage(maze, current, SIDES[[side]])
    visited[options[[side]] + 1] <- TRUE
    trail <- c(trail, options[[side]])
  }
  for (. in seq_len(max(1, size(maze) %/% 6))) {
    cell <- rng$below(size(maze))
    side <- SIDES[[rng$below(4) + 1]]
    if (!is.na(neighbor(maze, cell, side))) maze <- open_passage(maze, cell, side)
  }
  maze
}
