//! The smiler, which closes in one cell at a time along the shortest way.

use crate::maze::{Cell, Maze};

/// Where a smiler at `smiler` steps to reach `prey`.
pub fn stalk(maze: &Maze, smiler: Cell, prey: Cell) -> Cell {
    let distance = maze.distances(prey);
    maze.exits(smiler).find(|&other| distance[other] < distance[smiler]).unwrap_or(smiler)
}
