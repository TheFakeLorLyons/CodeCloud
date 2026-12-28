//! What the tests share, in a folder so that Cargo runs no tests of it.

use backrooms::{Escape, Level, Theme};

/// The lines an escape through the Lobby of `seed` tells.
pub fn told(seed: u32, moves: &str) -> Vec<String> {
    let mut lines = Vec::new();
    Escape::from(Level::generate(seed, 8, 5, Theme::Lobby)).play(moves, |line| lines.push(line));
    lines
}
