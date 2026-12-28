//! Level 0's corridors: a grid of cells carved into a maze by a walk that
//! backs up at dead ends, then opened into rooms.

use std::collections::VecDeque;
use std::ops::BitOr;

use crate::rng::Xorshift32;

/// A cell by its number, counted row by row.
pub type Cell = usize;

/// Where every wanderer starts.
pub const START: Cell = 0;

/// A side of a cell, one bit each.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
#[allow(missing_docs)]
pub enum Side {
    North = 0b0001,
    East = 0b0010,
    South = 0b0100,
    West = 0b1000,
}

impl Side {
    /// Every walk, draw, and search goes in this order.
    pub const ALL: [Side; 4] = [Side::North, Side::East, Side::South, Side::West];

    const fn opposite(self) -> Side {
        match self {
            Side::North => Side::South,
            Side::East => Side::West,
            Side::South => Side::North,
            Side::West => Side::East,
        }
    }

    const fn step(self) -> (isize, isize) {
        match self {
            Side::North => (0, -1),
            Side::East => (1, 0),
            Side::South => (0, 1),
            Side::West => (-1, 0),
        }
    }
}

/// The open sides of one cell.
#[derive(Clone, Copy, Debug, Default)]
struct Openings(u8);

impl Openings {
    fn has(self, side: Side) -> bool {
        self.0 & side as u8 != 0
    }
}

impl BitOr<Side> for Openings {
    type Output = Openings;

    fn bitor(self, side: Side) -> Openings {
        Openings(self.0 | side as u8)
    }
}

/// Cells and the passages between them.
#[derive(Clone, Debug)]
pub struct Maze {
    width: usize,
    height: usize,
    passages: Vec<Openings>,
}

impl Maze {
    fn solid(width: usize, height: usize) -> Self {
        Self { width, height, passages: vec![Openings::default(); width * height] }
    }

    /// How many cells the maze has, never none.
    #[allow(clippy::len_without_is_empty)]
    pub fn len(&self) -> usize {
        self.passages.len()
    }

    /// The width and the height, in cells.
    pub fn size(&self) -> (usize, usize) {
        (self.width, self.height)
    }

    /// The column and the row of `cell`.
    pub fn position(&self, cell: Cell) -> (usize, usize) {
        (cell % self.width, cell / self.width)
    }

    fn neighbor(&self, cell: Cell, side: Side) -> Option<Cell> {
        let (x, y) = self.position(cell);
        let (dx, dy) = side.step();
        let x = x.checked_add_signed(dx).filter(|&x| x < self.width)?;
        let y = y.checked_add_signed(dy).filter(|&y| y < self.height)?;
        Some(y * self.width + x)
    }

    fn open(&mut self, cell: Cell, side: Side) {
        if let Some(other) = self.neighbor(cell, side) {
            self.passages[cell] = self.passages[cell] | side;
            self.passages[other] = self.passages[other] | side.opposite();
        }
    }

    /// The cell beyond `side` of `cell`, when a passage leads there.
    pub fn through(&self, cell: Cell, side: Side) -> Option<Cell> {
        self.passages[cell].has(side).then(|| self.neighbor(cell, side)).flatten()
    }

    /// The cells one step from `cell`, in the order of the sides.
    pub fn exits<'maze>(&'maze self, cell: Cell) -> impl Iterator<Item = Cell> + 'maze {
        Side::ALL.into_iter().filter_map(move |side| self.through(cell, side))
    }

    /// The steps from `origin` to every cell.
    pub fn distances(&self, origin: Cell) -> Vec<usize> {
        let mut found = vec![usize::MAX; self.len()];
        let mut queue = VecDeque::from([origin]);
        found[origin] = 0;
        while let Some(cell) = queue.pop_front() {
            for other in self.exits(cell) {
                if found[other] == usize::MAX {
                    found[other] = found[cell] + 1;
                    queue.push_back(other);
                }
            }
        }
        found
    }
}

/// A maze of `width` by `height` cells, every one within reach.
pub fn carve(width: usize, height: usize, rng: &mut Xorshift32) -> Maze {
    let mut maze = Maze::solid(width, height);
    let mut visited = vec![false; maze.len()];
    let mut trail = vec![START];
    visited[START] = true;
    'walk: while let Some(&current) = trail.last() {
        let options: Vec<(Side, Cell)> = Side::ALL
            .iter()
            .filter_map(|&side| maze.neighbor(current, side).map(|other| (side, other)))
            .filter(|&(_, other)| !visited[other])
            .collect();
        let Some((side, other)) = rng.choice(&options) else {
            trail.pop();
            continue 'walk;
        };
        maze.open(current, side);
        visited[other] = true;
        trail.push(other);
    }
    for _ in 0..(maze.len() / 6).max(1) {
        let cell = rng.below(maze.len());
        maze.open(cell, Side::ALL[rng.below(Side::ALL.len())]);
    }
    maze
}
