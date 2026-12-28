//! The two programs: noclip prints a level, and escape plays one.

use std::io::{self, Read, Write};
use std::process::ExitCode;

use crate::options::{Options, Refusal};
use crate::{maze, notes, Escape};

/// A program's name, what it does, and whether it takes `--moves`.
struct Program {
    name: &'static str,
    description: &'static str,
    takes_moves: bool,
}

impl Program {
    fn usage(&self) -> String {
        let moves = if self.takes_moves { " [--moves MOVES]" } else { "" };
        format!(
            "usage: {} [-h] [--seed SEED] [--width WIDTH] [--height HEIGHT] [--level LEVEL]{moves}\n\n{}\n\n{}",
            self.name,
            self.description,
            notes::epilog::<72>(),
        )
    }

    /// Runs `body` with the options, or says why it cannot.
    fn run(&self, body: impl FnOnce(Options, &mut dyn Write) -> io::Result<()>) -> ExitCode {
        let mut output = io::stdout().lock();
        let ended = match Options::read(std::env::args().skip(1), self.takes_moves) {
            Ok(options) => body(options, &mut output),
            Err(Refusal::Help) => writeln!(output, "{}", self.usage()),
            Err(refusal) => {
                eprintln!("{}: {refusal}", self.name);
                return ExitCode::from(2);
            }
        };
        match ended {
            Ok(()) => ExitCode::SUCCESS,
            Err(_) => ExitCode::FAILURE,
        }
    }
}

/// Prints a level.
pub fn noclip() -> ExitCode {
    let program = Program { name: "noclip", description: "Prints a level of the Backrooms.", takes_moves: false };
    program.run(|options, output| {
        let level = options.level();
        writeln!(output, "{level}")?;
        writeln!(output, "{}", level.map(maze::START, level.smiler(), level.water()))?;
        writeln!(output, "{}", level.summary())
    })
}

/// Plays a level.
pub fn escape() -> ExitCode {
    const DESCRIPTION: &str = "Walks a level of the Backrooms toward its exit. Without --moves, \
                               they are read from standard input: w a s d to walk and x to wait.";
    Program { name: "escape", description: DESCRIPTION, takes_moves: true }.run(|mut options, output| {
        let moves = match options.moves.take() {
            Some(moves) => moves,
            None => {
                let mut typed = Vec::new();
                io::stdin().lock().read_to_end(&mut typed)?;
                String::from_utf8_lossy(&typed).into_owned()
            }
        };
        let level = options.level();
        writeln!(output, "{level}")?;
        let mut escape = Escape::from(level);
        writeln!(output, "{}", escape.map())?;
        let mut lines = Vec::new();
        escape.play(&moves, |line| lines.push(line));
        writeln!(output, "{}\n{}", lines.join("\n"), escape.map())
    })
}
