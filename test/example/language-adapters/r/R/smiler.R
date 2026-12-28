#' The smiler, which closes in one cell at a time along the shortest way.
NULL

stalk <- function(maze, smiler, prey) {
  away <- distances(maze, prey)
  if (away[smiler + 1] == 0) return(smiler)
  Find(function(other) away[other + 1] == away[smiler + 1] - 1, exits(maze, smiler))
}
