//! Escapes played through the library, as another crate would.

mod common;

use backrooms::{Level, Theme};
use common::told;

#[test]
fn an_escape_ends_at_the_exit() {
    let lines = told(43, "wx dsasdsddwawwddddds");
    assert!(lines.last().unwrap().starts_with("You noclip through the exit into Level 1"));
}

#[test]
fn letters_that_are_no_moves_take_no_turn() {
    assert_eq!(told(7, "?!"), ["Still wandering after 0 turns."]);
}

#[test]
fn levels_come_from_their_seeds() {
    let level = Level::generate(7, 8, 5, Theme::Lobby);
    assert_eq!(level.to_string(), "Level 0: The Lobby, seed 7, 8 by 5");
    assert_eq!(level.maze().distances(level.exit())[level.exit()], 0);
}
