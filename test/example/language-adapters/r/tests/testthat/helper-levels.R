# Loaded before every test file, which then share what it defines.

lobby <- function(seed = 7) generate_level(seed)

row_of <- function(level, row) draw_map(level)[[row]]
