# What both commands take on the command line, kept as OPTION_ variables.

OPTION_SEED=0 OPTION_WIDTH=8 OPTION_HEIGHT=5 OPTION_LEVEL=0 OPTION_MOVES=""
OPTION_HAS_MOVES=false

options_usage() {
  local extra=""
  if [[ $1 == escape ]]; then extra=" [--moves wasdx]"; fi
  printf 'usage: %s [--seed N] [--width W] [--height H] [--level 0|1|2]%s\n\n' "$1" "$extra"
  notes_epilog
}

# The whole numbers each numeric option takes, low and high inclusive.
declare -grA OPTION_LOW=([seed]=0 [width]=1 [height]=1 [level]=0)
declare -grA OPTION_HIGH=([seed]=4294967295 [width]=1000 [height]=1000 [level]=2)

options_fail() {
  printf '%s\n' "$1" >&2
  exit 2
}

# Sets OPTION_<NAME> from TEXT, a whole number within NAME's bounds.
options_whole_number() {
  local name=$1 text=$2
  if [[ $text =~ ^[0-9]{1,10}$ ]] && (( 10#$text >= OPTION_LOW[$name] && 10#$text <= OPTION_HIGH[$name] )); then
    printf -v "OPTION_${name^^}" '%d' $(( 10#$text ))
  else
    options_fail "--$name takes a whole number from ${OPTION_LOW[$name]} to ${OPTION_HIGH[$name]}"
  fi
}

# options_parse COMMAND ARGUMENT...: only escape takes --moves.
options_parse() {
  local command=$1
  shift
  while (( $# > 0 )); do
    case $1 in
      --seed | --width | --height | --level)
        options_whole_number "${1#--}" "${2-}"
        shift 2
        ;;
      --moves)
        [[ $command == escape ]] || options_fail "unknown option $1"
        (( $# > 1 )) || options_fail "--moves takes a value"
        OPTION_MOVES=$2 OPTION_HAS_MOVES=true
        shift 2
        ;;
      -h | --help)
        options_usage "$command"
        exit 0
        ;;
      *)
        options_fail "unknown option $1"
        ;;
    esac
  done
}
