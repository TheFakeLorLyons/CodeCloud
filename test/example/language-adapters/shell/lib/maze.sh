# Level 0's corridors: a grid of cells carved into a maze by a walk that
# backs up at dead ends, then opened into rooms. A cell is y * width + x, and
# PASSAGES holds each cell's open sides as bits.

# Every walk, draw, and search goes north, east, south, west, in that order.
readonly -a STEP_SIDE=(1 2 4 8) STEP_DX=(0 1 0 -1) STEP_DY=(-1 0 1 0) STEP_OPPOSITE=(4 8 1 2)
readonly SIDE_EAST=2 SIDE_SOUTH=4 START=0

declare -gi MAZE_WIDTH=0 MAZE_HEIGHT=0
declare -ga PASSAGES=() DISTANCE=()

maze_size() {
  REPLY=$(( MAZE_WIDTH * MAZE_HEIGHT ))
}

# REPLY: the cell beyond step $2 of cell $1, or -1 past the edge.
maze_neighbor() {
  local -i cell=$1 step=$2
  local -i x=$(( cell % MAZE_WIDTH + STEP_DX[step] )) y=$(( cell / MAZE_WIDTH + STEP_DY[step] ))
  if (( x >= 0 && x < MAZE_WIDTH && y >= 0 && y < MAZE_HEIGHT )); then
    REPLY=$(( y * MAZE_WIDTH + x ))
  else
    REPLY=-1
  fi
}

maze_open() {
  local -i cell=$1 step=$2
  maze_neighbor "$cell" "$step"
  (( PASSAGES[cell] |= STEP_SIDE[step], PASSAGES[REPLY] |= STEP_OPPOSITE[step] )) || true
}

# REPLY: the cell beyond step $2 of cell $1 when a passage leads there, or -1.
maze_through() {
  local -i cell=$1 step=$2
  if (( PASSAGES[cell] & STEP_SIDE[step] )); then
    maze_neighbor "$cell" "$step"
  else
    REPLY=-1
  fi
}

# Fills DISTANCE with each cell's steps from cell $1.
maze_distances() {
  local -i origin=$1 head=0 cell step
  local -a queue=("$origin")
  maze_size
  DISTANCE=()
  for (( cell = 0; cell < REPLY; cell++ )); do DISTANCE[cell]=-1; done
  DISTANCE[origin]=0
  while (( head < ${#queue[@]} )); do
    cell=${queue[head]}
    (( head += 1 ))
    for step in 0 1 2 3; do
      maze_through "$cell" "$step"
      if (( REPLY >= 0 && DISTANCE[REPLY] < 0 )); then
        DISTANCE[REPLY]=$(( DISTANCE[cell] + 1 ))
        queue+=("$REPLY")
      fi
    done
  done
}

maze_carve() {
  MAZE_WIDTH=$1 MAZE_HEIGHT=$2
  local -i cell step rooms
  local -a visited=([START]=1) trail=("$START") options
  local choice
  maze_size
  PASSAGES=()
  for (( cell = 0; cell < REPLY; cell++ )); do PASSAGES[cell]=0; done
  while (( ${#trail[@]} > 0 )); do
    cell=${trail[-1]}
    options=()
    for step in 0 1 2 3; do
      maze_neighbor "$cell" "$step"
      if (( REPLY >= 0 )) && [[ -z ${visited[REPLY]:-} ]]; then
        options+=("$step:$REPLY")
      fi
    done
    if (( ${#options[@]} == 0 )); then
      unset 'trail[-1]'
      continue
    fi
    rng_below "${#options[@]}"
    choice=${options[REPLY]}
    maze_open "$cell" "${choice%%:*}"
    visited[${choice##*:}]=1
    trail+=("${choice##*:}")
  done
  maze_size
  rooms=$(( REPLY / 6 > 1 ? REPLY / 6 : 1 ))
  while (( rooms-- > 0 )); do
    maze_size
    rng_below "$REPLY"
    cell=$REPLY
    rng_below 4
    step=$REPLY
    maze_neighbor "$cell" "$step"
    if (( REPLY >= 0 )); then
      maze_open "$cell" "$step"
    fi
  done
}
