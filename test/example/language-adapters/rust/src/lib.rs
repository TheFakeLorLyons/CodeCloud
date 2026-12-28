//! # The Backrooms
//!
//! Mazes of yellow rooms, and a game of escaping them.
//!
//! ```
//! let level = backrooms::Level::generate(7, 8, 5, backrooms::Theme::Lobby);
//! assert_eq!(level.maze().len(), 40);
//! ```

#![forbid(unsafe_code)]
#![warn(missing_docs)]

#[macro_use]
mod macros;

pub mod cli;
pub mod level;
mod game;
mod maze;
mod notes;
mod options;
mod rng;

/// Whatever else walks these halls. The module is written here and what is
/// in it has a file of its own.
pub mod entities {
    pub mod smiler;
}

pub use game::Escape;
pub use level::{theme::Theme, Level};
pub use maze::{Maze, Side};
pub use rng::Xorshift32 as Rng;

/// What most programs here start from, brought by one `*`.
pub mod prelude {
    pub use crate::{cli::*, Escape, Level};
    pub use std::process::ExitCode;
}
