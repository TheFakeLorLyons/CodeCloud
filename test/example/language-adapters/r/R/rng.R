#' Xorshift32, the generator every noclip shares, so one seed draws the
#' same level in every language. R's integers are signed and its doubles
#' whole up to 2^53, so the state is a double, XORed by halves.
#'
#' @importFrom methods setRefClass
NULL

WORD <- 2^32; HALF <- 2^16
GOLDEN <- 0x9E3779B9

`%xor%` <- function(a, b) {
  bitwXor(a %/% HALF, b %/% HALF) * HALF + bitwXor(a %% HALF, b %% HALF)
}

#' A generator with a state of its own, which a reference class keeps
#' without a copy for each draw.
#' @export
Xorshift32 <- setRefClass("Xorshift32",
  fields = list(state = "numeric"),
  methods = list(
    seeded = function(seed) {
      state <<- seed %xor% GOLDEN
      if (state == 0) state <<- 1
      invisible(.self)
    },
    draw = function() {
      x <- state
      x <- x %xor% ((x * 2^13) %% WORD)
      x <- x %xor% (x %/% 2^17)
      x <- x %xor% ((x * 2^5) %% WORD)
      state <<- x
      x
    },
    below = function(bound) {
      stopifnot("a draw needs at least one choice" = bound > 0)
      draw() %% bound
    }
  )
)

# A method added after its class, as R allows.
Xorshift32$methods(choice = function(options) options[[below(length(options)) + 1]])
