//! How a lossless production looks at the next token and takes it: with the trivia in front of it.
//!
//! The lexer gives trivia as tokens, so a production has to take them before it looks at what comes. To
//! take them in a look does no harm: they are the text's, and the tree's, whatever is decided then. Each
//! function here begins with that, and the productions use no other look, so none can forget it.
//!
//! # What is trivia
//!
//! Whatever [`Token::is_trivia`](tokora::Token::is_trivia) says. Which tokens that are is the dialect's
//! matter, and its own `trivia` module lists them.
//!
//! # Which kinds these are
//!
//! The lexer's, and not those of the tree: the two have names in common, and only a dialect's `kind_map`
//! speaks both. The lexer tells `\r`, `\n` and `\r\n` apart, where the tree has one kind for them. No
//! function here can show that, since none stops at a trivia. The text of a token in the tree does.
//!
//! # Where trivia go in the tree
//!
//! Into the node that is open when they are taken, at once. `apollo-parser` keeps them back until the
//! next real token is taken, so there they can go into a node that begins behind them. Here,
//!
//! - trivia in front of a node lie outside of it: the look that decides for the node takes them before
//!   the node begins;
//! - trivia behind a node often lie inside of it: only the look behind them shows that the node ends.
//!   In `{ a\n b }` the line break is the last child of the field `a`, which looked for its arguments
//!   there, and no child of the selection set.
//!
//! `tests/lossless_golden.rs` lists all pairs of both sorts, in both dialects.

use tokora::{SimpleSpan, Token as _, error::UnexpectedToken, span::Spanned, utils::DowncastRef};

use super::{
  LosslessContext,
  recover::report_unexpected,
  tk::{
    Context, Input, PResult,
    input::{Kind, Tok},
    problem::UnexpectedTokenOf,
  },
};

/// The kind of a token.
#[inline]
pub fn kind_of<'a, T: tokora::Token<'a>>(token: &T) -> T::Kind {
  token.kind()
}

/// Takes the trivia in front of the next token.
#[inline]
pub fn skip_trivia<'inp, C: Context<'inp>>(inp: &mut Input<'inp, C>) -> PResult<'inp, (), C> {
  while inp.head_satisfies(|token| token.is_trivia())? {
    inp.take();
  }
  Ok(())
}

/// Takes the trivia, and gives the kind of the token behind them, which stays. `None` is the end of
/// the source.
#[inline]
pub fn peek_kind<'inp, C: Context<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Option<Kind<'inp, C>>, C> {
  skip_trivia(inp)?;
  inp.peek()
}

/// Takes the trivia, and gives the token behind them as a `Projection`: a name as the keyword that it
/// spells. The token stays.
///
/// In both dialects a word is a keyword by its place alone. So the lexer gives a name for it, and
/// [`peek_kind`] cannot tell. `None` is a token that is no `Projection`, and the end of the source:
/// whoever asks wants one keyword, and in both cases it is not there.
#[inline]
pub fn peek_as<'inp, C, Projection>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Option<Projection>, C>
where
  C: Context<'inp>,
  Tok<'inp, C>: DowncastRef<Projection>,
{
  skip_trivia(inp)?;
  let projection = inp.peek_head_map(|token| token.data.downcast_ref())?;
  Ok(projection.flatten())
}

/// Takes the trivia, and the token behind them if it is of this kind. Did it?
///
/// The trivia are taken either way, and once: whoever looks next finds none.
#[inline]
pub fn eat_if<'inp, C: Context<'inp>>(
  inp: &mut Input<'inp, C>,
  kind: Kind<'inp, C>,
) -> PResult<'inp, bool, C> {
  skip_trivia(inp)?;
  Ok(inp.eat(kind)?.is_some())
}

/// Takes the trivia, and the token behind them, which has to be of this kind.
///
/// Another one stays, so that the recovery can put it into a node of its own. The error is **told here,
/// and given besides**. Whoever gets it goes on behind the wreckage and says nothing: this is the place
/// where something is wrong, and that one is not.
pub fn expect<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  kind: Kind<'inp, C>,
) -> PResult<'inp, (), C> {
  if eat_if(inp, kind)? {
    return Ok(());
  }
  report_unexpected(inp, kind)?;
  Err(inp.unexpected(kind))
}

/// The error that [`expect`] would tell, were `found` the next token: for a production that has seen it
/// from further away.
pub fn expected_at<'inp, C: LosslessContext<'inp>>(
  found: Spanned<Tok<'inp, C>, SimpleSpan>,
  kind: Kind<'inp, C>,
) -> C::Error {
  let error: UnexpectedTokenOf<'inp, C> =
    UnexpectedToken::expected_one(found.span, kind).with_found(found.data);
  error.into()
}
