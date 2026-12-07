// Escape: walking a level to its exit before the hum or the smiler
// catches up. Each move is a letter, w a s d to walk and x to wait.

import type { Level } from "./level.ts";
import { stalk } from "./smiler.ts";
import { isMove, Side, type Cell, type Move } from "./types.ts";

const MOVES: Readonly<Record<Exclude<Move, "x">, Side>> = { w: Side.North, a: Side.West, s: Side.South, d: Side.East };
const WATER_RESTORES = 4;

type Verb = "to" | "stays at" | "waits at";

export class Escape {
  player: Cell = 0;
  turn = 0;
  sanity: number;
  readonly water: Set<Cell>;
  smiler: Cell | null;

  constructor(readonly level: Level) {
    this.sanity = level.theme.sanity;
    this.water = new Set(level.water);
    this.smiler = level.smiler;
  }

  draw(): string[] {
    return this.level.draw(this.player, this.smiler, this.water);
  }

  *play(moves: Iterable<string>): Generator<string, void, undefined> {
    const { maze, theme } = this.level;
    for (const move of moves) {
      if (!isMove(move)) continue;
      this.turn += 1;
      let verb: Verb = "waits at";
      if (move !== "x") {
        const target = maze.through(this.player, MOVES[move]);
        if (target === null) verb = "stays at";
        else [this.player, verb] = [target, "to"];
      }
      const notes: string[] = [];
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
      if (ending !== undefined) {
        yield ending;
        return;
      }
    }
    yield `Still wandering after ${this.turn} turns.`;
  }

  ending(): string | undefined {
    const { exit, theme } = this.level;
    switch (true) {
      case this.player === exit:
        return `You noclip through the exit into Level ${theme.number + 1} after ${this.turn} turns.`;
      case this.smiler === this.player:
        return `The smiler grins. Caught on turn ${this.turn}.`;
      case this.sanity <= 0:
        return `The hum drowns out your thoughts. Lost on turn ${this.turn}.`;
      default:
        return undefined;
    }
  }
}
