// Escape: walking a level to its exit before the hum or the smiler
// catches up. Each move is a letter, w a s d to walk and x to wait.

import { Side, START } from "./maze.js";
import { stalk } from "./smiler.js";

const { NORTH, EAST, SOUTH, WEST } = Side;
const MOVES = new Map([["w", NORTH], ["a", WEST], ["s", SOUTH], ["d", EAST]]);
const WAIT = "x";
const WATER_RESTORES = 4;

export class Escape {
  player = START;
  turn = 0;

  constructor(level) {
    this.level = level;
    this.sanity = level.theme.sanity;
    this.water = new Set(level.water);
    this.smiler = level.smiler;
  }

  draw = () => this.level.draw(this.player, this.smiler, this.water);

  *play(moves) {
    const { maze, theme } = this.level;
    for (const move of moves) {
      if (!MOVES.has(move) && move !== WAIT) continue;
      this.turn += 1;
      let verb = "waits at";
      if (move !== WAIT) {
        const target = maze.through(this.player, MOVES.get(move));
        [this.player, verb] = target === null ? [this.player, "stays at"] : [target, "to"];
      }
      const notes = [];
      if (this.water.delete(this.player)) {
        this.sanity = Math.min(theme.sanity, this.sanity + WATER_RESTORES);
        notes.push("drank almond water");
      }
      this.sanity -= 1;
      if (this.smiler !== null) {
        if (this.turn % 2 === 0) this.smiler = stalk(maze, this.smiler, this.player);
        notes.push(`smiler ${maze.distances(this.player)[this.smiler]} away`);
      }
      const [x, y] = maze.position(this.player);
      yield [`turn ${this.turn}: ${move} ${verb} ${x},${y}`, `sanity ${this.sanity}`, ...notes].join("; ");
      const ending = this.ending();
      if (ending) {
        yield ending;
        return;
      }
    }
    yield `Still wandering after ${this.turn} turns.`;
  }

  ending() {
    const { exit, theme } = this.level;
    if (this.player === exit) return `You noclip through the exit into Level ${theme.number + 1} after ${this.turn} turns.`;
    if (this.smiler === this.player) return `The smiler grins. Caught on turn ${this.turn}.`;
    if (this.sanity <= 0) return `The hum drowns out your thoughts. Lost on turn ${this.turn}.`;
    return null;
  }
}
