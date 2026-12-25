//! How this dialect's productions look at the next token and take it, with the trivia in front of it:
//! [`crate::lossless::trivia`], over this dialect's tokens.
//!
//! # What counts as trivia
//!
//! What `LosslessToken::is_trivia` says — eight token forms:
//!
//! | Form | Bytes |
//! |---|---|
//! | `Bom` | `\u{FEFF}` |
//! | `Space` | `` ` ` `` |
//! | `Tab` | `\t` |
//! | `Newline` | `\n` |
//! | `CarriageReturn` | `\r` |
//! | `CarriageReturnAndNewline` | `\r\n` |
//! | `Comma` | `,` |
//! | `Comment` | `#` to the line terminator, terminator excluded |
//!
//! That is exactly GraphQL's `Ignored` production, and it is the same set `apollo-parser`
//! ignores — `is_whitespace_assimilated` (`lexer/mod.rs:602`) folds the BOM, the two space
//! forms and the two line terminators into one `Whitespace`, and `skip_ignored`
//! (`parser/mod.rs:236`) adds `Comment` and `Comma`. The sets agree; only the granularity
//! differs, and the coarser one is apollo's. `tests/lossless_trivia_atoms.rs` pins the set by
//! behaviour, form by form, so a lexer change that silently reclassifies one is a test failure
//! rather than a formatter bug found months later.
//!
//! **The comma is trivia, not punctuation.** GraphQL says so, and a reader coming from a
//! comma-separated language is the one most likely to misread it. It is not a separator any
//! production may require or count.

use smear_lexer::graphql::ContextualKeyword;

use super::{GraphqlLosslessContext, GraphqlLosslessInput};
use crate::lossless::tk::PResult;

pub(crate) use crate::lossless::trivia::{eat_if, expect, kind_of, peek_kind};

/// Takes the trivia, and gives the keyword that the token behind them spells, if it spells one. The
/// token stays.
#[inline]
pub(crate) fn peek_keyword<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, Option<ContextualKeyword>, C> {
  crate::lossless::trivia::peek_as(inp)
}

/// Each of these functions run by itself over a text, for `tests/lossless_trivia_atoms.rs`.
#[cfg(feature = "test-support")]
#[doc(hidden)]
pub mod test_support {
  use std::string::{String, ToString};

  use super::super::{
    coverage::node,
    runner::{DoorInput, parse_lossless_document},
  };
  use crate::graphql::kinds::SyntaxKind as K;

  /// What such a function gave, and the text that it took.
  #[derive(Debug, Clone, PartialEq, Eq)]
  pub struct Driven<T> {
    /// What it gave.
    pub result: T,
    /// The text of the node that it ran in: all that it took.
    pub committed: String,
  }

  /// The lexer's kinds, which these functions answer in.
  pub type Kind = smear_lexer::graphql::lossless::LosslessTokenKind;

  /// Runs `f` in a node of its own. What it leaves is taken behind that node.
  fn drive<'inp, T>(src: &'inp str, f: impl FnOnce(&mut DoorInput<'inp>) -> T) -> Driven<T> {
    let mut result = None;
    let parse = parse_lossless_document(
      src,
      Default::default(),
      |inp| {
        node(inp, K::Document, |inp| {
          result = Some(f(inp));
          Ok(())
        })
      },
      |_| {},
    );
    let node = parse.syntax().first_child();
    Driven {
      result: result.expect("the door runs its root"),
      committed: node.map(|node| node.text().to_string()).unwrap_or_default(),
    }
  }

  /// `super::peek_kind` over `src`. `None` is the end of the source: a failure is a panic, so that no
  /// test takes it for that.
  pub fn peek_kind_of(src: &str) -> Option<Kind> {
    drive(src, |inp| {
      super::peek_kind(inp).expect("no text here fails")
    })
    .result
  }

  /// `super::expect` for `{` over `src`: was it there, and what was taken?
  pub fn expect_brace_of(src: &str) -> Driven<bool> {
    drive(src, |inp| super::expect(inp, Kind::LBrace).is_ok())
  }

  /// `super::eat_if` for `{` over `src`: was it there, and what was taken?
  pub fn eat_if_brace_of(src: &str) -> Driven<bool> {
    drive(src, |inp| {
      super::eat_if(inp, Kind::LBrace).expect("no text here fails")
    })
  }
}
