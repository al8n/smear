//! The token mapper: which [`SyntaxKind`](crate::graphql::kinds::SyntaxKind) each lexer token
//! enters the tree as.
//!
//! The tree asks it once for every token that was taken. It is the only place the lexer's vocabulary
//! and the tree's kind space are put in correspondence, so a wrong arm here produces a tree
//! that round-trips perfectly and is wrong about every node it feeds.
//!
//! # The mapping is many-to-one, deliberately
//!
//! 27 kinds of the lexer enter a space of 25 token images. Two differences are pure
//! spelling — `Identifier`/`Name` and `InlineString`/`String` — and the rest is one genuine fold: the
//! lexer distinguishes `\r`, `\n` and `\r\n`, while the kind space carries a single `Newline` image.
//!
//! **That fold costs nothing a CST consumer can observe through kinds alone that it cannot
//! recover from text.** The tree keeps each token's bytes verbatim, so `tree.text()` still
//! reproduces the source exactly; only the *kind* is coarser. A consumer that needs to tell
//! CRLF from LF reads the token's text, exactly as it would to tell one comment from another.
//!
//! A coarser image space than the lexer's is the norm for a lossless GraphQL CST rather than a
//! design smell: `apollo-parser` folds harder still, carrying one `TokenKind::Whitespace`
//! (`// \r | \n |   | \t`, `lexer/token_kind.rs:18`) onto one `SyntaxKind::WHITESPACE` for
//! every horizontal *and* vertical whitespace form. This suite deliberately keeps `Space`,
//! `Tab` and `Newline` apart — a formatter reasoning about indentation and blank lines wants
//! those three distinguished by kind, and only the *spelling* of a line terminator is
//! genuinely a text-level detail.
//!
//! **Do not "repair" the fold by adding `CarriageReturn`/`CarriageReturnAndNewline` kinds.**
//! That breaks [`SyntaxKind::ALL`](crate::graphql::kinds::SyntaxKind::ALL)'s 88-kind pin and
//! buys nothing the text does not already give.
//!
//! # No wildcard arm
//!
//! The match is exhaustive with no `_` arm, so a new lexer token is a compile error here rather
//! than a token silently classified as filler. There is no way to refuse a token here, so the compiler
//! is the only place that check can live.

use smear_lexer::graphql::lossless::{LosslessToken, LosslessTokenKind as Kind};

use crate::graphql::kinds::SyntaxKind as K;

/// The kind a token enters the tree as.
#[inline]
pub fn token_kind<S>(token: &LosslessToken<S>) -> u16 {
  in_tree(token.kind()).raw()
}

/// [`token_kind`] as the tree's profile wants it. A token's text decides nothing in this dialect.
pub(super) fn mapper(kind: Kind, _: &str) -> u16 {
  in_tree(kind).raw()
}

/// The arms are in the order in which the kind space declares its token images.
const fn in_tree(kind: Kind) -> K {
  match kind {
    // ---- Token images ----
    Kind::Identifier => K::Name,
    Kind::Int => K::Int,
    Kind::Float => K::Float,
    Kind::InlineString => K::String,
    Kind::BlockString => K::BlockString,
    Kind::Dollar => K::Dollar,
    Kind::LParen => K::LParen,
    Kind::RParen => K::RParen,
    Kind::Spread => K::Spread,
    Kind::Colon => K::Colon,
    Kind::Equal => K::Equal,
    Kind::At => K::At,
    Kind::LBracket => K::LBracket,
    Kind::RBracket => K::RBracket,
    Kind::LBrace => K::LBrace,
    Kind::RBrace => K::RBrace,
    Kind::Pipe => K::Pipe,
    Kind::Bang => K::Bang,
    Kind::Ampersand => K::Ampersand,

    // ---- Trivia token images ----
    Kind::Space => K::Space,
    Kind::Tab => K::Tab,
    // The 3 -> 1 fold. `K::CarriageReturn` and `K::CarriageReturnAndNewline` do not exist and
    // must not be added; the three forms stay distinguishable through the token's text.
    Kind::Newline | Kind::CarriageReturn | Kind::CarriageReturnAndNewline => K::Newline,
    Kind::Comma => K::Comma,
    Kind::Comment => K::Comment,
    Kind::Bom => K::Bom,
  }
}
