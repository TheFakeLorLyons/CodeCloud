// A level of the Backrooms: its theme, its exit, the almond water lying
// about, and where the smiler waits, drawn as text.

import { carve, START, type Maze } from "./maze.ts";
import { Xorshift32 } from "./rng.ts";
import { Glyphs, numbered, type Theme } from "./themes.ts";
import { Side, type Cell } from "./types.ts";

export abstract class Drawing {
  abstract draw(player?: Cell, smiler?: Cell | null, water?: ReadonlySet<Cell>): string[];

  toString(): string {
    return this.draw().join("\n");
  }
}

export class Level extends Drawing {
  private constructor(
    readonly theme: Theme,
    readonly seed: number,
    readonly maze: Maze,
    readonly exit: Cell,
    readonly water: ReadonlySet<Cell>,
    readonly smiler: Cell | null,
  ) {
    super();
  }

  static generate(seed: number, width: number, height: number, { number = 0 }: { number?: number } = {}): Level {
    const rng = new Xorshift32(seed);
    const maze = carve(width, height, rng);
    const fromStart = maze.distances(START);
    const exit = fromStart.reduce<Cell>((best, distance, cell) => (distance > fromStart[best]! ? cell : best), START);
    const water = new Set<Cell>();
    const wanted = Math.max(1, Math.floor(maze.size / 10));
    while (water.size < wanted) {
      const cell = rng.below(maze.size);
      if (cell !== START && cell !== exit) water.add(cell);
    }
    const threshold = Math.floor((Math.max(...fromStart) + 1) / 2);
    const candidates = fromStart.flatMap((distance, cell) =>
      distance >= threshold && cell !== exit && !water.has(cell) ? [cell] : []);
    return new Level(numbered(number), seed, maze, exit, water,
                     candidates.length > 0 ? rng.choice(candidates) : null);
  }

  get banner(): string {
    const { theme: { number, title }, seed, maze: { width, height } } = this;
    return `Level ${number}: ${title}, seed ${seed}, ${width} by ${height}`;
  }

  summary(): string {
    const steps = this.maze.distances(START)[this.exit];
    const mood = this.smiler === null ? "absent" : "lurking";
    return `The exit is ${steps} steps away. Almond water: ${this.water.size}. The smiler is ${mood}.`;
  }

  override draw(player: Cell = START, smiler: Cell | null = this.smiler, water: ReadonlySet<Cell> = this.water): string[] {
    const { maze, theme } = this;
    const rows = Array.from({ length: 2 * maze.height + 1 }, () => Array<string>(2 * maze.width + 1).fill(theme.wall));
    for (let cell = 0; cell < maze.size; cell++) {
      const [x, y] = maze.position(cell);
      const row = rows[2 * y + 1]!;
      row[2 * x + 1] =
        cell === player ? Glyphs.player
        : cell === smiler ? Glyphs.smiler
        : cell === this.exit ? Glyphs.exit
        : water.has(cell) ? Glyphs.water
        : theme.floor;
      if (maze.isOpen(cell, Side.East)) row[2 * x + 2] = theme.floor;
      if (maze.isOpen(cell, Side.South)) rows[2 * y + 2]![2 * x + 1] = theme.floor;
    }
    return rows.map((row) => row.join(""));
  }
}
