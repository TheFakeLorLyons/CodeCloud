/// Shelves notes under a title and a level, each a function of its own.
/// A macro's text is no code yet, so `fn` below defines nothing.
macro_rules! notes {
    ($($(#[$attribute:meta])* $name:ident ($title:literal, level $level:literal) => $text:expr;)+) => {
        $($(#[$attribute])* fn $name() -> String {
            $crate::notes::signed($title, $level, $text)
        })+

        const SHELF: &[(&str, fn() -> String)] = &[$(($title, $name)),+];
    };
}

/// Ends the function around it with an error made as `format!` makes text.
macro_rules! refuse {
    ($($part:tt)*) => { return Err($crate::options::Refusal::Bad(format!($($part)*))) };
}
