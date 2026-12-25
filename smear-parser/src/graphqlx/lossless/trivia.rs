//! How this dialect's productions look at the next token and take it, with the trivia in front of it:
//! [`crate::lossless::trivia`], over this dialect's tokens.
//!
//! # What counts as trivia
//!
//! What `LosslessToken::is_trivia` says — the same eight token forms as GraphQL's: `Bom`, `Space`,
//! `Tab`, `Newline`, `CarriageReturn`, `CarriageReturnAndNewline`, `Comma` and `Comment`. GraphQLx
//! widens the *significant* vocabulary and leaves the ignored one alone;
//! `tests/lossless_x_trivia_atoms.rs` pins that by behaviour, form by form, rather than by this
//! sentence.
//!
//! **The comma is trivia, not punctuation**, here as in GraphQL, everywhere but between the braces
//! of a `const { … }` block. It is not a separator any production may require or count outside a
//! block — and GraphQLx's generic lists, `where` clauses and `use` groups are all comma-*tolerant*
//! rather than comma-separated for exactly that reason. Inside a block the lexer, which the block's
//! production has switched into the block's mode, makes a comma the token `Separator` while no `<`
//! is open, and the block's own grammar reads it.

use smear_lexer::graphqlx::lossless::{LosslessToken, LosslessTokenKind as Kind};

use super::{GraphqlxLosslessContext, GraphqlxLosslessInput, Keyword};
use crate::lossless::recover::look;
use tokora::PResult;

pub(crate) use crate::lossless::trivia::{eat_if, expect, kind_of, peek_kind};

/// Takes the trivia, and gives the keyword that the token behind them spells, if it spells one. The
/// token stays.
#[inline]
pub(crate) fn peek_keyword<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, Option<Keyword>, C> {
  crate::lossless::trivia::peek_as(inp)
}

/// Takes the trivia. Is the token behind them a number that begins with `-`?
///
/// It is the one number that an expression goes on with behind a value, where no second value may
/// follow: `HOUR-1`. In the run that reads such an expression it is a value wherever it stands.
#[inline]
pub(crate) fn peek_signed_number<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, bool, C> {
  peek_kind(inp)?;
  inp.head_satisfies(|token| match token {
    LosslessToken::LitInt(literal) => crate::graphqlx::begins_with_minus(literal.source_ref()),
    LosslessToken::LitFloat(literal) => crate::graphqlx::begins_with_minus(literal.source_ref()),
    _ => false,
  })
}

/// Takes the trivia, and gives the kind of the token **behind the next one**, without the trivia
/// between the two. Both stay.
///
/// `None` is a source that ends there, or a stop that stands there: whoever goes on comes to it.
#[inline]
pub(crate) fn kind_behind<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, Option<Kind>, C> {
  peek_kind(inp)?;
  Ok(look(inp, second_kind).ok().flatten())
}

/// [`kind_behind`] for a production that goes no further than a stop there.
///
/// A `use` path goes on at a `::` with a name behind it, and leaves one with none behind it to the
/// tree, which reads it as the way into a glob or a group. The run of an expression outside a block
/// ends at the next member's name, which is a name with a `:` behind it.
///
/// # A stop
///
/// The parse ends there, and the token in front of it is still the text's: it is taken, so that the stop
/// is met in its place, and told.
#[inline]
pub(crate) fn peek_second_kind<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, Option<Kind>, C> {
  peek_kind(inp)?;
  match look(inp, second_kind) {
    Ok(kind) => Ok(kind),
    Err(stop) => {
      inp.take();
      peek_kind(inp)?;
      Err(stop)
    }
  }
}

/// The kind behind the next token, which is taken: a look for it goes back.
fn second_kind<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, Option<Kind>, C> {
  if !inp.is_end()? {
    inp.take();
  }
  peek_kind(inp)
}

/// Each of these functions run by itself over a text, for `tests/lossless_x_trivia_atoms.rs`.
#[cfg(feature = "test-support")]
#[doc(hidden)]
pub mod test_support {
  use std::string::{String, ToString};

  use super::super::{
    coverage::node,
    runner::{DoorInput, parse_lossless_document},
  };
  use crate::graphqlx::kinds::SyntaxKind as K;

  /// What such a function gave, and the text that it took.
  #[derive(Debug, Clone, PartialEq, Eq)]
  pub struct Driven<T> {
    /// What it gave.
    pub result: T,
    /// The text of the node that it ran in: all that it took.
    pub committed: String,
  }

  /// The lexer's kinds, which these functions answer in.
  pub type Kind = smear_lexer::graphqlx::lossless::LosslessTokenKind;

  /// The words that are keywords by their place.
  pub type Keyword = smear_lexer::graphqlx::ContextualKeyword;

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

  /// `super::peek_keyword` over `src`. A failure is a panic, as in [`peek_kind_of`].
  pub fn peek_keyword_of(src: &str) -> Option<Keyword> {
    drive(src, |inp| {
      super::peek_keyword(inp).expect("no text here fails")
    })
    .result
  }

  /// `super::expect` for `{` over `src`: was it there, and what was taken?
  pub fn expect_brace_of(src: &str) -> Driven<bool> {
    drive(src, |inp| super::expect(inp, Kind::LBrace).is_ok())
  }

  /// `super::eat_if` for `{` over `src`: was it there, and what was taken?
  pub fn eat_if_brace_of(src: &str) -> Driven<bool> {
    eat_if_of(src, Kind::LBrace)
  }

  /// `super::eat_if` for `!` over `src`: was it there, and what was taken?
  pub fn eat_if_bang_of(src: &str) -> Driven<bool> {
    eat_if_of(src, Kind::Bang)
  }

  fn eat_if_of(src: &str, kind: Kind) -> Driven<bool> {
    drive(src, |inp| {
      super::eat_if(inp, kind).expect("no text here fails")
    })
  }

  /// `super::peek_second_kind` over `src`: what stands there, and what was taken?
  pub fn peek_second_kind_of(src: &str) -> Driven<Option<Kind>> {
    drive(src, |inp| {
      super::peek_second_kind(inp).expect("no text here fails")
    })
  }
}
