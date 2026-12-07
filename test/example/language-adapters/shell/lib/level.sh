# A level of the Backrooms: its theme, its exit, the almond water lying
# about, and where the smiler waits, drawn as text.

declare -g LEVEL_TITLE="" LEVEL_WALL="#" LEVEL_FLOOR="."
declare -gi LEVEL_NUMBER=0 LEVEL_SANITY=0 LEVEL_SEED=0 LEVEL_EXIT=0 LEVEL_SMILER=-1
declare -gA WATER=()

level_theme() {
  case $1 in
    0) LEVEL_TITLE="The Lobby" LEVEL_WALL="#" LEVEL_FLOOR="." LEVEL_SANITY=10 ;;
    1) LEVEL_TITLE="Habitable Zone" LEVEL_WALL="%" LEVEL_FLOOR="," LEVEL_SANITY=8 ;;
    2) LEVEL_TITLE="Pipe Dreams" LEVEL_WALL="=" LEVEL_FLOOR=":" LEVEL_SANITY=6 ;;
    *)
      printf 'no level %s in these Backrooms\n' "$1" >&2
      return 1
      ;;
  esac
  LEVEL_NUMBER=$1
}

# level_generate SEED WIDTH HEIGHT NUMBER
level_generate() {
  local -i cells=$(( $2 * $3 )) cell best=0 farthest=0 wanted threshold
  local -a candidates=()
  level_theme "$4" || return
  LEVEL_SEED=$1
  rng_seed "$1"
  maze_carve "$2" "$3"
  maze_distances "$START"
  for (( cell = 0; cell < cells; cell++ )); do
    if (( DISTANCE[cell] > DISTANCE[best] )); then best=$cell; fi
    if (( DISTANCE[cell] > farthest )); then farthest=${DISTANCE[cell]}; fi
  done
  LEVEL_EXIT=$best
  WATER=()
  wanted=$(( cells / 10 > 1 ? cells / 10 : 1 ))
  until (( ${#WATER[@]} == wanted )); do
    rng_below "$cells"
    if (( REPLY != START && REPLY != LEVEL_EXIT )); then WATER[$REPLY]=1; fi
  done
  threshold=$(( (farthest + 1) / 2 ))
  for (( cell = 0; cell < cells; cell++ )); do
    if (( DISTANCE[cell] >= threshold && cell != LEVEL_EXIT )) && [[ ! -v WATER[$cell] ]]; then
      candidates+=("$cell")
    fi
  done
  LEVEL_SMILER=-1
  if (( ${#candidates[@]} > 0 )); then
    rng_below "${#candidates[@]}"
    LEVEL_SMILER=${candidates[REPLY]}
  fi
}

level_banner() {
  printf 'Level %d: %s, seed %s, %d by %d\n' "$LEVEL_NUMBER" "$LEVEL_TITLE" "$LEVEL_SEED" "$MAZE_WIDTH" "$MAZE_HEIGHT"
}

level_summary() {
  local mood=absent
  if (( LEVEL_SMILER >= 0 )); then mood=lurking; fi
  maze_distances "$START"
  printf 'The exit is %d steps away. Almond water: %d. The smiler is %s.\n' \
    "${DISTANCE[LEVEL_EXIT]}" "${#WATER[@]}" "$mood"
}

# Puts the character $3 at column $2 of row $1 of the caller's rows, which
# bash's dynamic scope lets this function reach.
_level_put() {
  local -i row=$1 column=$2
  rows[row]="${rows[row]:0:column}$3${rows[row]:column+1}"
}

# level_draw PLAYER SMILER: the map, with the almond water still in WATER.
level_draw() {
  local -i player=$1 smiler=$2 cell x y
  local -a rows=()
  local wall_row glyph
  printf -v wall_row '%*s' $(( 2 * MAZE_WIDTH + 1 )) ''
  wall_row=${wall_row// /"$LEVEL_WALL"}
  for (( y = 0; y <= 2 * MAZE_HEIGHT; y++ )); do rows[y]=$wall_row; done
  for (( cell = 0; cell < MAZE_WIDTH * MAZE_HEIGHT; cell++ )); do
    x=$(( 2 * (cell % MAZE_WIDTH) + 1 )) y=$(( 2 * (cell / MAZE_WIDTH) + 1 ))
    if (( cell == player )); then glyph="@"
    elif (( cell == smiler )); then glyph="S"
    elif (( cell == LEVEL_EXIT )); then glyph="E"
    elif [[ -v WATER[$cell] ]]; then glyph="~"
    else glyph=$LEVEL_FLOOR
    fi
    _level_put "$y" "$x" "$glyph"
    (( PASSAGES[cell] & SIDE_EAST )) && _level_put "$y" $(( x + 1 )) "$LEVEL_FLOOR"
    (( PASSAGES[cell] & SIDE_SOUTH )) && _level_put $(( y + 1 )) "$x" "$LEVEL_FLOOR"
  done
  printf '%s\n' "${rows[@]}"
}
