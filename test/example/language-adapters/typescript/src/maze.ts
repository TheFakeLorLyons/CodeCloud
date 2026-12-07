// Level 0's corridors: a grid of cells carved into a maze by a walk that
// backs up at dead ends, then opened into rooms.

import { Side, type Cell, type Point, type Random, type Step } from "./types.ts";

export const START: Cell = 0;

// Every walk, draw, and search goes north, east, south, west, in that order.
export const STEPS = [
  { side: Side.North, dx: 0, dy: -1, opposite: Side.South },
  { side: Side.East, dx: 1, dy: 0, opposite: Side.West },
  { side: Side.South, dx: 0, dy: 1, opposite: Side.North },
  { side: Side.West, dx: -1, dy: 0, opposite: Side.East },
] as const satisfies readonly Step[];

export class Grid<Value> {
  protected readonly values: Value[];

  constructor(public readonly width: number, public readonly height: number, fill: Value) {
    this.values = Array.from({ length: width * height }, () => fill);
  }

  get size(): number {
    return this.width * this.height;
  }

  at(cell: Cell): Value {
    return this.values[cell]!;
  }

  position(cell: Cell): Point {
    return [cell % this.width, Math.floor(cell / this.width)];
  }

  neighbor(cell: Cell, { dx, dy }: Pick<Step, "dx" | "dy">): Cell | null {
    const [x, y] = this.position(cell);
    const [nx, ny] = [x + dx, y + dy];
    return nx >= 0 && nx < this.width && ny >= 0 && ny < this.height ? ny * this.width + nx : null;
  }

  *neighbors(cell: Cell): Generator<[Step, Cell]> {
    for (const step of STEPS) {
      const other = this.neighbor(cell, step);
      if (other !== null) yield [step, other];
    }
  }
}

export class Maze extends Grid<number> {
  constructor(width: number, height: number) {
    super(width, height, 0);
  }

  isOpen(cell: Cell, side: Side): boolean {
    return (this.at(cell) & side) !== 0;
  }

  open(cell: Cell, step: Step): void {
    const other = this.neighbor(cell, step);
    if (other === null) throw new Error(`no cell beyond ${this.position(cell).join(",")}`);
    this.values[cell] |= step.side;
    this.values[other] |= step.opposite;
  }

  through(cell: Cell, side: Side): Cell | null {
    const step = STEPS.find((candidate) => candidate.side === side)!;
    return this.isOpen(cell, side) ? this.neighbor(cell, step) : null;
  }

  *exits(cell: Cell): Generator<Cell, void, undefined> {
    for (const [{ side }, other] of this.neighbors(cell)) {
      if (this.isOpen(cell, side)) yield other;
    }
  }

  distances(origin: Cell): number[] {
    const found = new Array<number>(this.size).fill(-1);
    found[origin] = 0;
    const queue: Cell[] = [origin];
    while (queue.length > 0) {
      const cell = queue.shift()!;
      for (const other of this.exits(cell)) {
        if (found[other]! < 0) {
          found[other] = found[cell]! + 1;
          queue.push(other);
        }
      }
    }
    return found;
  }
}

export function carve(width: number, height: number, rng: Random): Maze {
  const maze = new Maze(width, height);
  const visited = new Set<Cell>([START]);
  const trail: Cell[] = [START];
  while (trail.length > 0) {
    const current = trail.at(-1)!;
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
  const rooms = Math.max(1, Math.floor(maze.size / 6));
  for (let room = 0; room < rooms; room++) {
    const cell = rng.below(maze.size);
    const step = STEPS[rng.below(4)]!;
    if (maze.neighbor(cell, step) !== null) maze.open(cell, step);
  }
  return maze;
}
