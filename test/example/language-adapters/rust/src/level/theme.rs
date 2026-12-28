//! How each level looks, and how long a mind lasts there.

use std::convert::TryFrom;

/// One of the levels these programs know.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[allow(missing_docs)]
pub enum Theme {
    Lobby,
    HabitableZone,
    PipeDreams,
}

/// What a theme draws with. The marks are characters, and '"' or '\'' or a
/// lifetime such as 'static would be easy to take for one another.
pub(super) struct Look {
    pub title: &'static str,
    pub wall: char,
    pub floor: char,
    pub sanity: i32,
}

static LOOKS: [Look; 3] = [
    Look { title: "The Lobby", wall: '#', floor: '.', sanity: 10 },
    Look { title: "Habitable Zone", wall: '%', floor: ',', sanity: 8 },
    Look { title: "Pipe Dreams", wall: '\x3D', floor: '\u{3a}', sanity: 6 },
];

impl Theme {
    /// The level's number.
    pub fn number(self) -> u32 {
        self as u32
    }

    /// The most sanity a wanderer has here.
    pub fn sanity(self) -> i32 {
        self.look().sanity
    }

    pub(super) fn look(self) -> &'static Look {
        &LOOKS[self as usize]
    }
}

impl TryFrom<u32> for Theme {
    type Error = String;

    fn try_from(number: u32) -> Result<Self, Self::Error> {
        match number {
            0 => Ok(Theme::Lobby),
            1 => Ok(Theme::HabitableZone),
            2 => Ok(Theme::PipeDreams),
            _ => Err(format!("no level {number} in these Backrooms")),
        }
    }
}
