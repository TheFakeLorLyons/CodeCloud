# Escape: walking a level to its exit before the hum or the smiler catches
# up. Each move is a letter, w a s d to walk and x to wait.

readonly WATER_RESTORES=4
declare -gi PLAYER=0 TURN=0 SANITY=0 SMILER=-1

escape_begin() {
  PLAYER=$START TURN=0 SANITY=$LEVEL_SANITY SMILER=$LEVEL_SMILER
}

# Moves the smiler one cell toward the player along the shortest way.
escape_stalk() {
  local -i step here=$SMILER
  maze_distances "$PLAYER"
  if (( DISTANCE[here] == 0 )); then return 0; fi
  for step in 0 1 2 3; do
    maze_through "$here" "$step"
    if (( REPLY >= 0 && DISTANCE[REPLY] == DISTANCE[here] - 1 )); then
      SMILER=$REPLY
      return 0
    fi
  done
}

escape_ending() {
  if (( PLAYER == LEVEL_EXIT )); then
    printf 'You noclip through the exit into Level %d after %d turns.\n' $(( LEVEL_NUMBER + 1 )) "$TURN"
  elif (( SMILER == PLAYER )); then
    printf 'The smiler grins. Caught on turn %d.\n' "$TURN"
  elif (( SANITY <= 0 )); then
    printf 'The hum drowns out your thoughts. Lost on turn %d.\n' "$TURN"
  else
    return 1
  fi
}

# escape_play MOVES: one line for every turn taken, then how it ended.
escape_play() {
  local moves=$1 move verb notes
  local -i index step
  for (( index = 0; index < ${#moves}; index++ )); do
    move=${moves:index:1}
    case $move in
      w) step=0 ;;
      d) step=1 ;;
      s) step=2 ;;
      a) step=3 ;;
      x) step=-1 ;;
      *) continue ;;
    esac
    TURN+=1
    verb="waits at"
    if (( step >= 0 )); then
      maze_through "$PLAYER" "$step"
      if (( REPLY >= 0 )); then PLAYER=$REPLY verb="to"; else verb="stays at"; fi
    fi
    notes=""
    if [[ -v WATER[$PLAYER] ]]; then
      unset "WATER[$PLAYER]"
      SANITY=$(( SANITY + WATER_RESTORES < LEVEL_SANITY ? SANITY + WATER_RESTORES : LEVEL_SANITY ))
      notes+="; drank almond water"
    fi
    SANITY=$(( SANITY - 1 ))
    if (( SMILER >= 0 )); then
      if (( TURN % 2 == 0 )); then escape_stalk; fi
      maze_distances "$PLAYER"
      notes+="; smiler ${DISTANCE[SMILER]} away"
    fi
    printf 'turn %d: %s %s %d,%d; sanity %d%s\n' "$TURN" "$move" "$verb" \
      $(( PLAYER % MAZE_WIDTH )) $(( PLAYER / MAZE_WIDTH )) "$SANITY" "$notes"
    if escape_ending; then return 0; fi
  done
  printf 'Still wandering after %d turns.\n' "$TURN"
}
