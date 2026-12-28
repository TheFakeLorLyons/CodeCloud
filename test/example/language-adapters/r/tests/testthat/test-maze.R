test_that("every cell is reached from the start", {
  rng <- Xorshift32$new()$seeded(43)
  maze <- carve(6, 4, rng)
  expect_true(all(distances(maze, START) >= 0))
  expect_equal(size(maze), 24)
})

test_that("a passage opens from both of its sides", {
  maze <- new("Maze", width = 2, height = 1, passages = integer(2))
  maze <- open_passage(maze, 0, SIDES[["east"]])
  expect_equal(maze@passages, c(2L, 8L))
  expect_true(is.na(through(maze, 0, SIDES[["south"]])))
})
