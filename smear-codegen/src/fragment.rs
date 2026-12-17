//! The Rust fragments a schema embeds, `@rust`'s strings, and the one door through which they are
//! parsed: a stated size limit, syn's parse, and the check for a keyword of Rust 2024 written bare.
//!
//! # The limit
//!
//! syn's parser, its walk, prettyplease's printer and the drop of a parsed tree each recurse once
//! for each level a fragment nests, and a level can cost one byte, `!` in `!!!true` or `&` in
//! `&&&u8`. So a fragment of more than [`LIMIT`] bytes is refused at its string, as smear refuses
//! at a stated limit, and a fragment within it nests at most [`LIMIT`] levels deep.
//!
//! The limit is measured. `fragment::tests::measure_frames` runs what the pipeline does with a
//! fragment in the debug profile, which is how a build script compiles: the parse, the walk, an
//! item that holds the fragment printed, that item's text parsed back and its tokens compared, and
//! the drops. For each shape it finds the deepest depth that fits a stack of 4 MiB and of 8 MiB,
//! and the bytes a level costs between them. On aarch64 macOS with rustc 1.102.0-nightly
//! (2026-12-10):
//!
//! | Shape | Bytes a level |
//! | --- | --- |
//! | a unary chain, `!!!true` | 3 666 |
//! | a `&` chain and a `*const ` chain in a type | 28 926 |
//! | nested parentheses, brackets and blocks | 11 214, 12 336, 18 558 |
//! | nested generics, `A<A<u8>>`, and in a path, `a::<a::<a>>` | 45 100 |
//! | nested closures, `\|\| \|\| x` | 13 530 |
//!
//! [`FRAME`] is the largest, rounded up. [`LIMIT`] times [`FRAME`], times 4, with the share of the
//! modules an item is printed inside and smear's own 2 MiB, fits in
//! [`STACK`](crate::build::STACK), the stack the build helper runs on, as a constant assertion
//! there checks.

use syn::parse::Parse;

use crate::keyword::{self, Bare, Names};

/// The most bytes a Rust fragment may hold: 256, which no type, path or expression of the kind
/// `@rust` takes nears, and a longer one can stand in Rust behind a path.
pub(crate) const LIMIT: usize = 256;

/// The most stack one level of a fragment's nesting was measured to cost, in bytes, in the debug
/// profile, over the shapes the module's docs name: 45 100 for nested generics, rounded up to 45
/// KiB.
pub(crate) const FRAME: usize = 45 << 10;

/// Why a fragment is refused.
#[derive(Debug)]
pub(crate) enum Refused {
  /// It holds more than [`LIMIT`] bytes: this many.
  TooLong(usize),
  /// syn does not parse it as what was asked for.
  Syntax(syn::Error),
  /// It names a keyword of Rust 2024 that syn reads as an identifier, written bare.
  Keyword(Bare),
}

/// `text` parsed as a `T`, once it is checked to hold at most [`LIMIT`] bytes, and the parsed tree
/// to name no keyword of Rust 2024, the output's edition, bare.
pub(crate) fn parse<T: Parse + Names>(text: &str) -> Result<T, Refused> {
  if text.len() > LIMIT {
    return Err(Refused::TooLong(text.len()));
  }
  let parsed = syn::parse_str::<T>(text).map_err(Refused::Syntax)?;
  match keyword::bare(&parsed) {
    Some(bare) => Err(Refused::Keyword(bare)),
    None => Ok(parsed),
  }
}

#[cfg(test)]
mod tests;
