//! Escape: walking a level to its exit before the hum or the smiler
//! catches up. Each move is a letter, w a s d to walk and x to wait.

use crate::entities::smiler;
use crate::level::{Level, Map, Water};
use crate::maze::{Cell, Side, START};

const WATER_RESTORES: i32 = 4;

/// What a letter asks for.
enum Move {
    Walk(Side),
    Wait,
}

impl Move {
    fn from_letter(letter: char) -> Option<Self> {
        Some(match letter {
            'w' => Self::Walk(Side::North),
            'a' => Self::Walk(Side::West),
            's' => Self::Walk(Side::South),
            'd' => Self::Walk(Side::East),
            'x' => Self::Wait,
            _ => return None,
        })
    }
}

/// How an escape ends.
enum Ending {
    Out { next_level: u32 },
    Caught,
    Lost,
}

/// A wanderer in a level.
pub struct Escape {
    level: Level,
    player: Cell,
    smiler: Option<Cell>,
    water: Water,
    sanity: i32,
    turn: u32,
}

impl From<Level> for Escape {
    fn from(level: Level) -> Self {
        Escape { player: START, smiler: level.smiler(), water: level.water().clone(), sanity: level.theme().sanity(), turn: 0, level }
    }
}

impl Escape {
    /// The map as it stands.
    pub fn map(&self) -> Map<'_> {
        self.level.map(self.player, self.smiler, &self.water)
    }

    /// Takes the turns `moves` spells, giving a line for each to `tell`,
    /// and then one for how the escape ended.
    pub fn play<F>(&mut self, moves: &str, mut tell: F)
    where
        F: FnMut(String),
    {
        for (letter, action) in moves.chars().filter_map(|letter| Some((letter, Move::from_letter(letter)?))) {
            tell(self.take(letter, action));
            if let Some(ending) = self.ending() {
                return tell(self.describe(ending));
            }
        }
        tell(format!("Still wandering after {} turns.", self.turn));
    }

    fn take(&mut self, letter: char, action: Move) -> String {
        self.turn += 1;
        let verb = match action {
            Move::Wait => "waits at",
            Move::Walk(side) => match self.level.maze().through(self.player, side) {
                Some(target) => {
                    self.player = target;
                    "to"
                }
                None => "stays at",
            },
        };
        let mut notes = Vec::new();
        if self.water.remove(&self.player) {
            self.sanity = (self.sanity + WATER_RESTORES).min(self.level.theme().sanity());
            notes.push(String::from("drank almond water"));
        }
        self.sanity -= 1;
        if let Some(lurking) = self.smiler.as_mut() {
            if self.turn % 2 == 0 {
                *lurking = smiler::stalk(self.level.maze(), *lurking, self.player);
            }
            notes.push(format!("smiler {} away", self.level.maze().distances(self.player)[*lurking]));
        }
        let (x, y) = self.level.maze().position(self.player);
        let first = format!("turn {}: {letter} {verb} {x},{y}; sanity {}", self.turn, self.sanity);
        std::iter::once(first).chain(notes).collect::<Vec<_>>().join("; ")
    }

    fn ending(&self) -> Option<Ending> {
        if self.player == self.level.exit() {
            Some(Ending::Out { next_level: self.level.theme().number() + 1 })
        } else if self.smiler == Some(self.player) {
            Some(Ending::Caught)
        } else if self.sanity <= 0 {
            Some(Ending::Lost)
        } else {
            None
        }
    }

    fn describe(&self, ending: Ending) -> String {
        let turn = self.turn;
        match ending {
            Ending::Out { next_level } => format!("You noclip through the exit into Level {next_level} after {turn} turns."),
            Ending::Caught => format!("The smiler grins. Caught on turn {turn}."),
            Ending::Lost => format!("The hum drowns out your thoughts. Lost on turn {turn}."),
        }
    }
}
