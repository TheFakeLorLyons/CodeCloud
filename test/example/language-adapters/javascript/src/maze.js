// Level 0's corridors: a grid of cells carved into a maze by a walk that
// backs up at dead ends, then opened into rooms.

export const Side = Object.freeze({ NORTH: 1, EAST: 2, SOUTH: 4, WEST: 8 });

// Every walk, draw, and search goes north, east, south, west, in that order.
export const STEPS = Object.freeze([
  { side: Side.NORTH, dx: 0, dy: -1, opposite: Side.SOUTH },
  { side: Side.EAST, dx: 1, dy: 0, opposite: Side.WEST },
  { side: Side.SOUTH, dx: 0, dy: 1, opposite: Side.NORTH },
  { side: Side.WEST, dx: -1, dy: 0, opposite: Side.EAST },
]);

export const START = 0;

export class Maze {
  static #count = 0;

  static {
    Object.defineProperty(this, "carved", { get: () => Maze.#count });
  }

  constructor(width, height) {
    Object.assign(this, { width, height });
    this.passages = new Array(width * height).fill(0);
    Maze.#count += 1;
  }

  get size() {
    return this.width * this.height;
  }

  position(cell) {
    return [cell % this.width, Math.floor(cell / this.width)];
  }

  neighbor(cell, { dx, dy }) {
    const [x, y] = this.position(cell);
    const [nx, ny] = [x + dx, y + dy];
    return nx >= 0 && nx < this.width && ny >= 0 && ny < this.height ? ny * this.width + nx : null;
  }

  *neighbors(cell) {
    for (const step of STEPS) {
      const other = this.neighbor(cell, step);
      if (other !== null) yield [step, other];
    }
  }

  open(cell, step) {
    const other = this.neighbor(cell, step) ?? fail(`no cell beyond ${this.position(cell)}`);
    this.passages[cell] |= step.side;
    this.passages[other] |= step.opposite;
  }

  through(cell, side) {
    const step = STEPS.find((candidate) => candidate.side === side);
    return this.passages[cell] & side ? this.neighbor(cell, step) : null;
  }

  *exits(cell) {
    for (const [{ side }, other] of this.neighbors(cell)) {
      if (this.passages[cell] & side) yield other;
    }
  }

  distances(origin) {
    const found = new Array(this.size).fill(-1);
    found[origin] = 0;
    for (const queue = [origin]; queue.length > 0; ) {
      const cell = queue.shift();
      for (const other of this.exits(cell)) {
        if (found[other] < 0) {
          found[other] = found[cell] + 1;
          queue.push(other);
        }
      }
    }
    return found;
  }
}

function fail(message) {
  throw new Error(message);
}

export function carve(width, height, rng) {
  const maze = new Maze(width, height);
  const visited = new Set([START]);
  const trail = [START];
  while (trail.length) {
    const current = trail.at(-1);
    const options = [...maze.neighbors(current)].filter(([, other]) => !visited.has(other));
    if (options.length === 0) {
      trail.pop();
      continue;
    }
    const [step, other] = rng.choice(options);
    maze.open(current, step);
    visited.add(other);
    trail.push(other);
  }
  for (let room = 0, rooms = Math.max(1, Math.floor(maze.size / 6)); room < rooms; room++) {
    const cell = rng.below(maze.size);
    const step = STEPS[rng.below(4)];
    if (maze.neighbor(cell, step) !== null) maze.open(cell, step);
  }
  return maze;
}
