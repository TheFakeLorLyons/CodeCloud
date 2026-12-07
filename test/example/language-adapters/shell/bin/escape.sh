#!/usr/bin/env bash
# Plays a level: bin/escape.sh --seed 7 --moves ddssa
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
source "$here/../lib/rng.sh"
source "$here/../lib/maze.sh"
source "$here/../lib/level.sh"
source "$here/../lib/game.sh"
source "$here/../lib/notes.sh"
source "$here/../lib/options.sh"

trap 'printf "\nThe lights flicker off.\n" >&2' INT

options_parse escape "$@"
level_generate "$OPTION_SEED" "$OPTION_WIDTH" "$OPTION_HEIGHT" "$OPTION_LEVEL"
escape_begin
level_banner
level_draw "$PLAYER" "$SMILER"
if [[ $OPTION_HAS_MOVES == false ]]; then
  OPTION_MOVES=$(cat)
fi
escape_play "$OPTION_MOVES"
level_draw "$PLAYER" "$SMILER"
