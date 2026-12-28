# Noclip in Rust

Rust 1.66 or later, with nothing but the standard library.

```sh
cargo run --bin noclip -- --seed 7
cargo run --bin escape -- --seed 7 --moves ssdddwdsssdwddwwwaaaaas
cargo test
```

| File | Shows |
| --- | --- |
| `Cargo.toml` | A package whose library goes by another name, `backrooms` |
| `src/lib.rs` | Modules declared, one of them written in braces with a file inside it, names passed on with `pub use`, one of them renamed, and a prelude |
| `src/macros.rs` | `macro_rules!` that write functions and a `return`, reached by the files after `#[macro_use]` and by `$crate` |
| `src/rng.rs` | A tuple struct, a `const fn`, and an endless `Iterator` |
| `src/maze.rs` | An enum of bits, an operator given to a type, a returned `impl Iterator` with a lifetime, `let … else`, and a labeled loop |
| `src/level/mod.rs` | A local that shares its module's name, `self::` and `crate::` paths, and two types that `Display` draws |
| `src/level/theme.rs` | `TryFrom`, a `static` table, `pub(super)`, and characters written as escapes beside a lifetime |
| `src/entities/smiler.rs` | A module that `src/lib.rs` declares inside another |
| `src/game.rs` | Enums that carry values, a `where` clause, and matches within matches |
| `src/notes.rs` | An atomic counter, a constant argument, a comment within a comment, and raw strings full of code |
| `src/options.rs` | An error type of its own, `?`, a generic function, and `<Theme as TryFrom<u32>>::try_from` |
| `src/cli.rs` | Closures given to a method, `dyn Write`, and exit codes |
| `src/bin/` | Two programs that use the library as another crate does, one through its prelude |
| `tests/` | Tests that share a module, `tests/common/mod.rs` |
