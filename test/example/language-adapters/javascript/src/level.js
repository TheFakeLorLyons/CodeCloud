// A level of the Backrooms: its theme, its exit, the almond water lying
// about, and where the smiler waits, drawn as text.

import { createRequire } from "node:module";
import { Xorshift32 } from "./rng.js";
import * as corridors from "./maze.js";
import { START, Side } from "./maze.js";

const require = createRequire(import.meta.url);
const { numbered, glyphs } = require("#themes");

export default class Level {
  constructor({ theme, seed, maze, exit, water = new Set(), smiler = null }) {
    Object.assign(this, { theme, seed, maze, exit, water, smiler });
  }

  static generate(seed, width, height, { number = 0 } = {}) {
    const rng = new Xorshift32(seed);
    const maze = corridors.carve(width, height, rng);
    const fromStart = maze.distances(START);
    const exit = fromStart.reduce((best, distance, cell) => (distance > fromStart[best] ? cell : best), 0);
    const water = new Set();
    for (let placed = 0, wanted = Math.max(1, Math.floor(maze.size / 10)); placed < wanted; placed++) {
      let cell;
      do cell = rng.below(maze.size);
      while (water.has(cell) || cell === START || cell === exit);
      water.add(cell);
    }
    const threshold = Math.floor((Math.max(...fromStart) + 1) / 2);
    const candidates = fromStart.flatMap((distance, cell) =>
      distance >= threshold && cell !== exit && !water.has(cell) ? [cell] : []);
    return new Level({
      theme: numbered(number),
      seed,
      maze,
      exit,
      water,
      smiler: candidates.length ? rng.choice(candidates) : null,
    });
  }

  get banner() {
    const { theme: { number, title }, seed, maze: { width, height } } = this;
    return `Level ${number}: ${title}, seed ${seed}, ${width} by ${height}`;
  }

  summary() {
    const steps = this.maze.distances(START)[this.exit];
    const mood = this.smiler === null ? "absent" : "lurking";
    return `The exit is ${steps} steps away. Almond water: ${this.water.size}. The smiler is ${mood}.`;
  }

  draw(player = START, smiler = this.smiler, water = this.water) {
    const { maze, theme } = this;
    const rows = Array.from({ length: 2 * maze.height + 1 }, () => Array(2 * maze.width + 1).fill(theme.wall));
    for (let cell = 0; cell < maze.size; cell++) {
      const [x, y] = maze.position(cell);
      rows[2 * y + 1][2 * x + 1] =
        cell === player ? glyphs.player
        : cell === smiler ? glyphs.smiler
        : cell === this.exit ? glyphs.exit
        : water.has(cell) ? glyphs.water
        : theme.floor;
      if (maze.passages[cell] & Side.EAST) rows[2 * y + 1][2 * x + 2] = theme.floor;
      if (maze.passages[cell] & Side.SOUTH) rows[2 * y + 2][2 * x + 1] = theme.floor;
    }
    return rows.map((row) => row.join(""));
  }
}
