// The first line of --help.

export default (command, extra) => {
  const moves = "moves" in extra ? " [--moves wasdx]" : "";
  return `usage: ${command} [--seed N] [--width W] [--height H] [--level 0|1|2]${moves}`;
};
