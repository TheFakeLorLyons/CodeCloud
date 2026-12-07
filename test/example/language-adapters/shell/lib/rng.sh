# Xorshift32, the generator every noclip shares, so one seed draws the same
# level in every language. Bash arithmetic is 64-bit, so each shift left is
# masked back to 32 bits. Results come back in REPLY, since a subshell would
# lose the generator's state.

readonly RNG_MASK=0xFFFFFFFF
readonly RNG_GOLDEN=0x9E3779B9
declare -gi RNG_STATE=1

rng_seed() {
  RNG_STATE=$(( ($1 ^ RNG_GOLDEN) & RNG_MASK ))
  if (( RNG_STATE == 0 )); then
    RNG_STATE=1
  fi
}

rng_next() {
  local -i x=$RNG_STATE
  x=$(( x ^ ((x << 13) & RNG_MASK) ))
  x=$(( x ^ (x >> 17) ))
  x=$(( x ^ ((x << 5) & RNG_MASK) ))
  RNG_STATE=$x
  REPLY=$x
}

function rng_below {
  local -i bound=$1
  if (( bound <= 0 )); then
    echo "a draw needs at least one choice" >&2
    return 1
  fi
  rng_next
  REPLY=$(( REPLY % bound ))
}
