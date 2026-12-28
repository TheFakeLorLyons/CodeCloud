//! A level of the Backrooms: its theme, its exit, the almond water lying
//! about, and where the smiler waits, drawn as text.

pub mod theme;

use std::collections::HashSet;
use std::fmt::{self, Display, Formatter};

use self::theme::Theme;
use crate::maze::{self, Cell, Maze, Side, START};
use crate::rng::Xorshift32;

/// The cells that still hold almond water.
pub type Water = HashSet<Cell>;

/// A level as its seed made it.
#[derive(Clone, Debug)]
pub struct Level {
    theme: Theme,
    seed: u32,
    maze: Maze,
    exit: Cell,
    water: Water,
    smiler: Option<Cell>,
}

impl Level {
    /// The level that `seed` makes, `width` by `height` cells.
    pub fn generate(seed: u32, width: usize, height: usize, theme: Theme) -> Level {
        let mut rng = Xorshift32::new(seed);
        // A local that shares its module's name, which stays apart from it.
        let maze = maze::carve(width, height, &mut rng);
        let from_start = maze.distances(START);
        let farthest = from_start.iter().copied().max().unwrap_or_default();
        let exit = from_start.iter().position(|&steps| steps == farthest).unwrap_or(START);
        let mut water = Water::new();
        while water.len() < (maze.len() / 10).max(1) {
            let cell = rng.below(maze.len());
            if cell != START && cell != exit {
                water.insert(cell);
            }
        }
        let lairs: Vec<Cell> = (0..maze.len())
            .filter(|cell| from_start[*cell] >= (farthest + 1) / 2)
            .filter(|cell| *cell != exit && !water.contains(cell))
            .collect();
        let smiler = rng.choice(&lairs);
        Level { theme, seed, maze, exit, water, smiler }
    }

    /// The theme it is drawn with.
    pub fn theme(&self) -> Theme {
        self.theme
    }

    /// Its corridors.
    pub fn maze(&self) -> &Maze {
        &self.maze
    }

    /// The cell that leads out.
    pub fn exit(&self) -> Cell {
        self.exit
    }

    /// Where almond water lies at first.
    pub fn water(&self) -> &Water {
        &self.water
    }

    /// Where the smiler waits at first, if there is one.
    pub fn smiler(&self) -> Option<Cell> {
        self.smiler
    }

    /// The map with a wanderer and a smiler where they stand.
    pub fn map<'a>(&'a self, player: Cell, smiler: Option<Cell>, water: &'a Water) -> Map<'a> {
        Map { level: self, player, smiler, water }
    }

    /// The line under a level's map.
    pub fn summary(&self) -> String {
        let steps = self.maze.distances(START)[self.exit];
        let mood = if self.smiler.is_some() { "lurking" } else { "absent" };
        format!("The exit is {steps} steps away. Almond water: {}. The smiler is {mood}.", self.water.len())
    }
}

/// The first line of every program here.
impl Display for Level {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let (width, height) = self.maze.size();
        write!(f, "Level {}: {}, seed {}, {width} by {height}", self.theme.number(), self.theme.look().title, self.seed)
    }
}

/// A level at one moment, which `Display` draws.
#[derive(Clone, Copy)]
pub struct Map<'a> {
    level: &'a Level,
    player: Cell,
    smiler: Option<Cell>,
    water: &'a Water,
}

impl Map<'_> {
    fn glyph(&self, cell: Cell) -> char {
        match cell {
            _ if cell == self.player => '@',
            _ if Some(cell) == self.smiler => 'S',
            _ if cell == self.level.exit => 'E',
            _ if self.water.contains(&cell) => '~',
            _ => self.level.theme.look().floor,
        }
    }
}

impl<'a> Display for Map<'a> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let Level { theme, maze, .. } = self.level;
        let theme::Look { wall, floor, .. } = *theme.look();
        let (width, height) = maze.size();
        let mut rows = vec![vec![wall; 2 * width + 1]; 2 * height + 1];
        for cell in 0..maze.len() {
            let (x, y) = maze.position(cell);
            rows[2 * y + 1][2 * x + 1] = self.glyph(cell);
            if maze.through(cell, Side::East).is_some() {
                rows[2 * y + 1][2 * x + 2] = floor;
            }
            if maze.through(cell, Side::South).is_some() {
                rows[2 * y + 2][2 * x + 1] = floor;
            }
        }
        let lines: Vec<String> = rows.into_iter().map(String::from_iter).collect();
        f.write_str(&lines.join("\n"))
    }
}
