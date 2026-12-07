// The smiler, which closes in one cell at a time along the shortest way.

import type { Maze } from "./maze.ts";
import type { Cell } from "./types.ts";

export function stalk(maze: Maze, smiler: Cell, prey: Cell): Cell;
export function stalk(maze: Maze, smiler: null, prey: Cell): null;
export function stalk(maze: Maze, smiler: Cell | null, prey: Cell): Cell | null {
  if (smiler === null) return null;
  const distance = maze.distances(prey);
  if (distance[smiler] === 0) return smiler;
  for (const other of maze.exits(smiler)) {
    if (distance[other] === distance[smiler]! - 1) return other;
  }
  return smiler;
}
