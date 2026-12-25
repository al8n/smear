//! The combinator substrate: the generic vocabulary every parser atom is built from.
//!
//! # The Lego rule
//!
//! Atoms are Lego bricks. A brick knows the shape of its studs, never the colour
//! of the wall it ends up in. Concretely, code in this module and every atom
//! layered on top of it speaks only the *generic* vocabulary:
//!
//! - `L: Lexer<'inp>` and the token *capability* traits it satisfies,
//! - the language marker `Lang`,
//! - the aliases and bundles re-exported here ([`SliceOf`], [`ErrorOf`],
//!   [`ComposableEmitter`], [`ParseCtx`]) — promoted to tokora 0.2.0, where the
//!   definitions now live.
//!
//! It never names a concrete `SyntacticToken`, a concrete `SyntacticLexer`, or a
//! dialect error type. Those are studs the *consumer* plugs in when it picks a
//! lexer and an error sink; keeping them out of the atoms is what lets one atom
//! serve GraphQL and GraphQL-like dialects over `str` and `[u8]` alike.
//!
//! [`SliceOf`] and [`ErrorOf`] name the two projections atoms reach for
//! constantly — the source slice a lexer yields and the error its context
//! emits — without spelling out the nested associated-type paths each time.
//! [`ComposableEmitter`] and [`ParseCtx`] collapse the family of emitter
//! sub-traits and the context requirements into a single bound apiece, so an
//! atom's signature carries one `Ctx: ParseCtx<'inp, L>` instead of the whole
//! ladder.
//!
//! [`Equivalent`] is re-exported as the house
//! cross-flavor comparison trait, so a dispatch can byte-compare a source slice
//! against a spelling (`slice.equivalent("true")`) without an `AsRef<[u8]>`
//! detour that pins the source representation.
//!
//! A composite node takes tokora's **trimmed span**, from the first token's start to the last
//! committed token's end, through [`spanned_trimmed`](tokora::ParseInput::spanned_trimmed), or
//! [`InputRef::cursor_trimmed`](tokora::InputRef::cursor_trimmed) followed by
//! [`InputRef::span_since_trimmed`](tokora::InputRef::span_since_trimmed). A production never
//! takes a lookahead `.spanned()`. See tokora's [span rules](tokora::span#the-two-span-rules).

mod token;

pub use token::*;
pub use tokora::{
  ComposableParseContext as ParseCtx, ErrorOf, emitter::ComposableEmitter, lexer::SliceOf,
  utils::Equivalent,
};

use tokora::error::{NonAssociativeChain, PrattStackFull, UnexpectedEoLhs, UnexpectedEoRhs};

/// The four refusals tokora's flat expression driver may raise beside an end of input, as one
/// bound.
///
/// [`flat`](tokora::pratt::flat)'s `parse_into` bounds the error of its context by a conversion
/// from each refusal it can return: the end of input [`ParseCtx`] already carries, and these
/// four, an operand missing at a term, an operand missing after an infix operator, a repeated
/// non-associative operator, and a full operator stack. A production that reads an expression
/// through that driver carries this bound, and so does every production that can reach one.
///
/// It is implemented for every type that has the four conversions, and asks nothing more.
pub trait FromExpressionRefusals<Lang: ?Sized>:
  From<UnexpectedEoLhs<usize, Lang>>
  + From<UnexpectedEoRhs<usize, Lang>>
  + From<NonAssociativeChain<usize, Lang>>
  + From<PrattStackFull<usize, Lang>>
{
}

impl<Lang: ?Sized, T> FromExpressionRefusals<Lang> for T where
  T: From<UnexpectedEoLhs<usize, Lang>>
    + From<UnexpectedEoRhs<usize, Lang>>
    + From<NonAssociativeChain<usize, Lang>>
    + From<PrattStackFull<usize, Lang>>
{
}

#[cfg(all(test, any(feature = "std", feature = "alloc")))]
mod tests;
