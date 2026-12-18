//! The Rust fragments a schema embeds, `@rust`'s strings, and the one door through which
//! smear-codegen parses them: a stated size limit, syn's parse, and the check for a keyword of Rust
//! 2024 written bare.
//!
//! A hook's items are the build script's own code, which smear-codegen prints as they are: how deep
//! they nest is the hook's to bound. A hook that turns a schema's strings into Rust, an `@extern`
//! type among them, parses them through [`parse`], under the limit smear-codegen holds its own
//! strings to.
//!
//! # The limit
//!
//! syn's parser, its walk, prettyplease's printer, proc-macro2's `Display` of a group and the drop
//! of a parsed tree each recurse once for each level a fragment nests, and a level can cost one
//! byte, `!` in `!!!true` or `&` in `&&&u8`. So a fragment of more than [`LIMIT`] bytes is refused
//! at its string, as smear refuses at a stated limit, and a fragment within it nests at most
//! [`LIMIT`] levels deep.
//!
//! The limit is measured. `fragment::tests::measure_frames` runs what the pipeline does with a
//! fragment in the debug profile, which is how a build script compiles: the parse, the walk, an
//! item that holds the fragment published, prettyplease's text and `Display`'s each lexed back by
//! proc-macro2 and its tokens compared, and the drops. For each shape it finds the deepest depth
//! that fits a stack of 4 MiB and of 8 MiB, and the bytes a level costs between them. On aarch64
//! macOS with rustc 1.102.0-nightly (2026-12-10):
//!
//! | Shape | Bytes a level |
//! | --- | --- |
//! | a unary chain, `!!!true` | 3 692 |
//! | a `&` chain and a `*const ` chain in a type | 28 926 |
//! | nested parentheses, brackets and blocks | 11 096, 12 192, 18 396 |
//! | nested generics, `A<A<u8>>`, and in a path, `a::<a::<a>>` | 45 100 |
//! | nested closures, `\|\| \|\| x` | 13 530 |
//!
//! The largest, rounded up to 45 KiB a level, times [`LIMIT`], times 4, with the share of the
//! modules an item is printed inside and smear's own 2 MiB, fits in
//! [`STACK`](crate::build::STACK), the stack the build helper runs on, as a constant assertion
//! there checks. A thread of fewer bytes holds less: [`parse`] runs on the caller's.

use core::fmt;

use syn::{Expr, ExprPath, Ident, Path, Type, parse::Parse};

pub use crate::keyword::Bare;
use crate::keyword::{self, Names};

/// The most bytes a Rust fragment may hold: 256, which no type, path or expression of the kind
/// `@rust` takes nears, and a longer one can stand in Rust behind a path.
pub const LIMIT: usize = 256;

/// The most stack one level of a fragment's nesting was measured to cost, in bytes, in the debug
/// profile, over the shapes the module's docs name: 45 100 for nested generics, rounded up to 45
/// KiB.
pub(crate) const FRAME: usize = 45 << 10;

/// The syntax a fragment is parsed as: an identifier, a path, an expression's path, a type or an
/// expression. smear-codegen implements it for these alone.
pub trait Fragment: Parse + Names {}

impl Fragment for Ident {}
impl Fragment for Path {}
impl Fragment for ExprPath {}
impl Fragment for Type {}
impl Fragment for Expr {}

/// Why [`parse`] refused a fragment.
#[derive(Debug)]
#[non_exhaustive]
pub enum Refused {
  /// It holds more than [`LIMIT`] bytes: this many.
  TooLong(usize),
  /// syn does not parse it as what was asked for.
  Syntax(syn::Error),
  /// It names a keyword of Rust 2024 that syn reads as an identifier, written bare.
  Keyword(Bare),
}

impl fmt::Display for Refused {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::TooLong(length) => write!(
        f,
        "the fragment holds {length} bytes, past the {LIMIT} a Rust fragment may hold"
      ),
      Self::Syntax(error) => write!(f, "{error}"),
      Self::Keyword(bare) => write!(
        f,
        "it names `{}`, a keyword of Rust 2024: {}",
        bare.word(),
        bare.advice()
      ),
    }
  }
}

impl core::error::Error for Refused {
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    match self {
      Self::Syntax(error) => Some(error),
      _ => None,
    }
  }
}

/// `text` parsed as a `T`, once it is checked to hold at most [`LIMIT`] bytes, and the parsed tree
/// to name no keyword of Rust 2024, the output's edition, bare where syn models a name: each
/// identifier, lifetime and label, a macro's path and an attribute's among them.
///
/// That check is early and finite. What syn keeps as tokens is not judged: a macro's body, an
/// attribute's tokens, and syntax syn does not model, a grouped import among it. A bare `gen` there
/// reaches the generated file, and rustc reports it there.
///
/// # Errors
///
/// [`Refused`], saying which of the three it failed.
///
/// # Examples
///
/// ```
/// use smear_codegen::{fragment::{self, Refused}, syn::Type};
///
/// let view: Type = fragment::parse("&'static str").expect("a type");
/// assert!(matches!(fragment::parse::<Type>("&'gen str"), Err(Refused::Keyword(_))));
/// let deep = "&".repeat(fragment::LIMIT) + "u8";
/// assert!(matches!(fragment::parse::<Type>(&deep), Err(Refused::TooLong(_))));
/// # let _ = view;
/// ```
pub fn parse<T: Fragment>(text: &str) -> Result<T, Refused> {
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
