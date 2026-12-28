//! The options both programs share, read without help.

use std::fmt;
use std::ops::RangeInclusive;
use std::str::FromStr;

use crate::level::theme::Theme;
use crate::Level;

/// Why the options lead to no level.
#[derive(Debug, PartialEq)]
pub enum Refusal {
    /// The usage was asked for.
    Help,
    /// Something is wrong with them, which the text says.
    Bad(String),
}

impl fmt::Display for Refusal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Refusal::Help => f.write_str("the usage was asked for"),
            Refusal::Bad(why) => f.write_str(why),
        }
    }
}

impl std::error::Error for Refusal {}

/// The options, with their defaults.
#[derive(Debug)]
pub struct Options {
    seed: u32,
    width: usize,
    height: usize,
    level: Theme,
    /// The moves, when they were given.
    pub moves: Option<String>,
}

impl Default for Options {
    fn default() -> Self {
        Self { seed: 0, width: 8, height: 5, level: Theme::Lobby, moves: None }
    }
}

impl Options {
    /// Reads `arguments`, where only some programs take `--moves`.
    pub fn read(arguments: impl IntoIterator<Item = String>, takes_moves: bool) -> Result<Self, Refusal> {
        let mut options = Self::default();
        let mut remaining = arguments.into_iter();
        while let Some(name) = remaining.next() {
            let mut value = || remaining.next().ok_or_else(|| Refusal::Bad(format!("{name} needs a value")));
            match name.as_str() {
                "-h" | "--help" => return Err(Refusal::Help),
                "--seed" => options.seed = whole_number(&name, &value()?, 0..=u32::MAX)?,
                "--width" => options.width = whole_number(&name, &value()?, 1..=1000)?,
                "--height" => options.height = whole_number(&name, &value()?, 1..=1000)?,
                "--level" => options.level = <Theme as TryFrom<u32>>::try_from(whole_number(&name, &value()?, 0..=2)?).map_err(Refusal::Bad)?,
                "--moves" if takes_moves => options.moves = Some(value()?),
                _ => refuse!("no option is called {name:?}"),
            }
        }
        Ok(options)
    }

    /// The level they ask for.
    pub fn level(&self) -> Level {
        Level::generate(self.seed, self.width, self.height, self.level)
    }
}

fn whole_number<N>(name: &str, text: &str, range: RangeInclusive<N>) -> Result<N, Refusal>
where
    N: FromStr + PartialOrd + fmt::Display,
{
    // A u32 would read "+7" too, which no other example does.
    match text.parse::<N>() {
        Ok(number) if text.bytes().all(|byte| matches!(byte, b'0'..=b'9')) && range.contains(&number) => Ok(number),
        _ => refuse!("{name} takes a whole number from {} to {}, not {text:?}", range.start(), range.end()),
    }
}
