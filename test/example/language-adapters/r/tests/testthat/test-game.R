describe("an escape", {
  it("waits in place, and tires", {
    escape <- new_escape(lobby())
    expect_match(play(escape, "x")[[1]], "^turn 1: x waits at 0,0; sanity 9")
  })

  it("starts on the first cell", {
    expect_equal(substr(row_of(lobby(), 2), 2, 2), GLYPHS[["player"]])
  })
})
