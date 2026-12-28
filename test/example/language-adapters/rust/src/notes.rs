//! Field notes left by earlier wanderers, shown under `--help`.

use std::sync::atomic::{AtomicUsize, Ordering};

/// How many notes have been read, which any thread may ask.
static READ: AtomicUsize = AtomicUsize::new(0);

notes! {
    almond_water("almond water", level 0) => "Drink it. It tastes of almonds, and the hum grows quieter for a while.";
    // The words below sit in strings, where no reader should take them for code.
    smilers("smilers", level 1) => r"Teeth and eyes in the dark. Walk away\nslowly; it moves on every second step.";
    /* Nor these, /* which a comment within a comment */ fn hides() {} still holds. */
    exits("exits", level 2) => r#"Some say the exit hums at another pitch. Some say there is "no exit",
        only the walls repeating fn, struct, and use crate::exit;"#;
}

pub(crate) fn signed(title: &str, level: u8, text: &str) -> String {
    READ.fetch_add(1, Ordering::Relaxed);
    format!("[level {level}] {title}: {text}")
}

/// Every note, wrapped to `WIDTH` characters.
pub(crate) fn epilog<const WIDTH: usize>() -> String {
    let before = READ.load(Ordering::Relaxed);
    let pages: Vec<String> = SHELF.iter().map(|(_, write)| wrap::<WIDTH>(&write())).collect();
    debug_assert!(READ.load(Ordering::Relaxed) >= before + SHELF.len(), "every note was read");
    pages.join("\n\n")
}

fn wrap<const WIDTH: usize>(text: &str) -> String {
    text.split_whitespace().fold(String::new(), |mut page, word| {
        let line = page.rsplit('\n').next().map_or(0, |line| line.chars().count());
        if !page.is_empty() {
            page.push(if line + 1 + word.chars().count() > WIDTH { '\n' } else { ' ' });
        }
        page + word
    })
}

#[cfg(test)]
mod tests {
    use super::{epilog, wrap};

    #[test]
    fn notes_keep_to_their_width() {
        assert!(epilog::<40>().lines().all(|line| line.len() <= 40));
        assert_eq!(wrap::<9>("a hum of lights"), "a hum of\nlights");
    }
}
