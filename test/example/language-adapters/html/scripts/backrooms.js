// The Backrooms in the browser: the same levels and escapes the command-line
// examples print, from the same seeds.

class Xorshift32 {
  #state;

  constructor(seed) {
    this.#state = (seed ^ 0x9e3779b9) >>> 0 || 1;
  }

  next() {
    let x = this.#state;
    x = (x ^ (x << 13)) >>> 0;
    x = (x ^ (x >>> 17)) >>> 0;
    x = (x ^ (x << 5)) >>> 0;
    return (this.#state = x);
  }

  below(bound) {
    return this.next() % bound;
  }

  choice(options) {
    return options[this.below(options.length)];
  }
}

// Every walk, draw, and search goes north, east, south, west, in that order.
const STEPS = [
  { side: 1, opposite: 4, dx: 0, dy: -1 },
  { side: 2, opposite: 8, dx: 1, dy: 0 },
  { side: 4, opposite: 1, dx: 0, dy: 1 },
  { side: 8, opposite: 2, dx: -1, dy: 0 },
];
const [NORTH, EAST, SOUTH, WEST] = STEPS;
const START = 0;

export const THEMES = [
  { number: 0, title: "The Lobby", wall: "#", floor: ".", sanity: 10 },
  { number: 1, title: "Habitable Zone", wall: "%", floor: ",", sanity: 8 },
  { number: 2, title: "Pipe Dreams", wall: "=", floor: ":", sanity: 6 },
];

class Maze {
  constructor(width, height) {
    Object.assign(this, { width, height, passages: new Uint8Array(width * height) });
  }

  get size() {
    return this.passages.length;
  }

  neighbor(cell, { dx, dy }) {
    const x = (cell % this.width) + dx;
    const y = Math.floor(cell / this.width) + dy;
    return x >= 0 && x < this.width && y >= 0 && y < this.height ? y * this.width + x : null;
  }

  through(cell, step) {
    return this.passages[cell] & step.side ? this.neighbor(cell, step) : null;
  }

  open(cell, step) {
    this.passages[cell] |= step.side;
    this.passages[this.neighbor(cell, step)] |= step.opposite;
  }

  distances(origin) {
    const found = new Array(this.size).fill(-1);
    const queue = [origin];
    found[origin] = 0;
    for (const cell of queue) {
      for (const step of STEPS) {
        const other = this.through(cell, step);
        if (other !== null && found[other] < 0) {
          found[other] = found[cell] + 1;
          queue.push(other);
        }
      }
    }
    return found;
  }
}

function carve(width, height, random) {
  const maze = new Maze(width, height);
  const visited = new Set([START]);
  const trail = [START];
  while (trail.length > 0) {
    const current = trail.at(-1);
    const unvisited = STEPS.filter((step) => {
      const other = maze.neighbor(current, step);
      return other !== null && !visited.has(other);
    });
    if (unvisited.length === 0) {
      trail.pop();
      continue;
    }
    const step = random.choice(unvisited);
    const next = maze.neighbor(current, step);
    maze.open(current, step);
    visited.add(next);
    trail.push(next);
  }
  for (let rooms = Math.max(1, Math.floor(maze.size / 6)); rooms > 0; rooms--) {
    const cell = random.below(maze.size);
    const step = STEPS[random.below(4)];
    if (maze.neighbor(cell, step) !== null) maze.open(cell, step);
  }
  return maze;
}

export class Level {
  static generate(seed, width, height, number = 0) {
    const random = new Xorshift32(seed);
    const maze = carve(width, height, random);
    const fromStart = maze.distances(START);
    const farthest = Math.max(...fromStart);
    const exit = fromStart.indexOf(farthest);
    const water = new Set();
    const wanted = Math.max(1, Math.floor(maze.size / 10));
    while (water.size < wanted) {
      const cell = random.below(maze.size);
      if (cell !== START && cell !== exit) water.add(cell);
    }
    const threshold = Math.floor((farthest + 1) / 2);
    const candidates = fromStart.flatMap((distance, cell) =>
      distance >= threshold && cell !== exit && !water.has(cell) ? [cell] : [],
    );
    const smiler = candidates.length > 0 ? random.choice(candidates) : null;
    return new Level({ theme: THEMES[number], seed, maze, exit, water, smiler });
  }

  constructor(parts) {
    Object.assign(this, parts);
  }

  get banner() {
    const { theme, seed, maze } = this;
    return `Level ${theme.number}: ${theme.title}, seed ${seed}, ${maze.width} by ${maze.height}`;
  }

  get summary() {
    const mood = this.smiler === null ? "absent" : "lurking";
    const steps = this.maze.distances(START)[this.exit];
    return `The exit is ${steps} steps away. Almond water: ${this.water.size}. The smiler is ${mood}.`;
  }

  draw(player = START, smiler = this.smiler, water = this.water) {
    const { maze, theme } = this;
    const rows = Array.from({ length: 2 * maze.height + 1 }, () => Array(2 * maze.width + 1).fill(theme.wall));
    for (let cell = 0; cell < maze.size; cell++) {
      const x = 2 * (cell % maze.width) + 1;
      const y = 2 * Math.floor(cell / maze.width) + 1;
      rows[y][x] =
        cell === player ? "@" : cell === smiler ? "S" : cell === this.exit ? "E" : water.has(cell) ? "~" : theme.floor;
      if (maze.passages[cell] & EAST.side) rows[y][x + 1] = theme.floor;
      if (maze.passages[cell] & SOUTH.side) rows[y + 1][x] = theme.floor;
    }
    return rows.map((row) => row.join(""));
  }
}

const WALKS = { w: NORTH, d: EAST, s: SOUTH, a: WEST };
const WATER_RESTORES = 4;

export class Escape {
  player = START;
  turn = 0;
  ended = false;

  constructor(level) {
    Object.assign(this, { level, sanity: level.theme.sanity, smiler: level.smiler, water: new Set(level.water) });
  }

  draw() {
    return this.level.draw(this.player, this.smiler, this.water);
  }

  // The lines one key adds: none for a key that is no move, else the turn's
  // line and, when the turn ends the escape, how it ended.
  take(letter) {
    if (this.ended || !(letter in WALKS || letter === "x")) return [];
    const { maze } = this.level;
    this.turn += 1;
    let verb = "waits at";
    if (letter in WALKS) {
      const next = maze.through(this.player, WALKS[letter]);
      verb = next === null ? "stays at" : "to";
      this.player = next ?? this.player;
    }
    const notes = [];
    if (this.water.delete(this.player)) {
      this.sanity = Math.min(this.sanity + WATER_RESTORES, this.level.theme.sanity);
      notes.push("drank almond water");
    }
    this.sanity -= 1;
    if (this.smiler !== null) {
      if (this.turn % 2 === 0) this.smiler = this.#stalked();
      notes.push(`smiler ${maze.distances(this.player)[this.smiler]} away`);
    }
    const x = this.player % maze.width;
    const y = Math.floor(this.player / maze.width);
    const line = [`turn ${this.turn}: ${letter} ${verb} ${x},${y}`, `sanity ${this.sanity}`, ...notes].join("; ");
    const ending = this.#ending();
    this.ended = ending !== null;
    return ending === null ? [line] : [line, ending];
  }

  stop() {
    if (this.ended) return [];
    this.ended = true;
    return [`Still wandering after ${this.turn} turns.`];
  }

  #stalked() {
    const { maze } = this.level;
    const distance = maze.distances(this.player);
    if (distance[this.smiler] === 0) return this.smiler;
    for (const step of STEPS) {
      const next = maze.through(this.smiler, step);
      if (next !== null && distance[next] === distance[this.smiler] - 1) return next;
    }
    return this.smiler;
  }

  #ending() {
    if (this.player === this.level.exit) {
      return `You noclip through the exit into Level ${this.level.theme.number + 1} after ${this.turn} turns.`;
    }
    if (this.smiler === this.player) return `The smiler grins. Caught on turn ${this.turn}.`;
    if (this.sanity <= 0) return `The hum drowns out your thoughts. Lost on turn ${this.turn}.`;
    return null;
  }
}
