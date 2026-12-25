//! The token mapper: which [`SyntaxKind`](crate::graphqlx::kinds::SyntaxKind) each lexer token
//! enters the tree as.
//!
//! It is the only place where the lexer's vocabulary meets the tree's kind space. A wrong arm here gives
//! a tree that round-trips and is wrong about every node it feeds.
//!
//! # The mapping is many-to-one, deliberately, and exactly once
//!
//! 44 `LosslessToken` variants enter a space of 42 token images. Seven differences are pure
//! spelling — `Identifier`/`Name`, `LitInt`/`Int`, `LitFloat`/`Float`, `LitInlineStr`/
//! `InlineString`, `LitBlockStr`/`BlockString`, `LitChar`/`Char`, `LitPrefixedStr`/
//! `PrefixedString` — and the rest is one genuine fold: the lexer
//! distinguishes `\r`, `\n` and `\r\n`, while the kind space carries a single `Newline` image.
//!
//! **That fold costs nothing a CST consumer can observe through kinds alone that it cannot
//! recover from text.** The tree keeps each token's bytes verbatim, so `tree.text()` still
//! reproduces the source exactly; only the *kind* is coarser. A consumer that needs to tell CRLF
//! from LF reads the token's text, exactly as it would to tell one comment from another.
//!
//! `Space` and `Tab` are **not** folded, and neither is `Bom`. They are three different
//! characters a formatter branches on, not three spellings of one — and folding the BOM into
//! whitespace, which `apollo-parser` does (`is_whitespace_assimilated`, `lexer/mod.rs:602`), would
//! be a *second* many-to-one that `tests/lossless_x_kind_map.rs` exists to refuse.
//!
//! # The radix is not a kind distinction
//!
//! GraphQLx's numeric tokens carry payloads GraphQL's do not: `LitInt(LitInt<S>)` where `LitInt<S>
//! = Decimal | Hex | Binary | Octal` (`smear-lexer/src/graphqlx/mod.rs:55`), and
//! `LitFloat(LitFloat<S>)` where `LitFloat<S> = Decimal | Hex` (`:134`). The kind space has a
//! single [`Int`](crate::graphqlx::kinds::SyntaxKind::Int) image and a single
//! [`Float`](crate::graphqlx::kinds::SyntaxKind::Float), so **all four radices map to one image
//! and all two do**, and the radix stays readable from the token's text exactly as the
//! line-terminator spelling does. That is not a fold in the sense above: the *lexer kind* is
//! already one `Int`, so nothing is being collapsed at this boundary at all.
//!
//! # The wildcard arm is forced, and what stands in for the compiler
//!
//! GraphQL's `kind_map` has no wildcard. Here one is needed: the lexer's kinds are
//! `#[non_exhaustive]`, which binds a `match` in another crate, and `smear-lexer` is one.
//!
//! Three things stand in for the exhaustiveness check the compiler cannot give:
//!
//! 1. **The wildcard panics.** It does not fall back to a filler kind, so a token this mapper does
//!    not name stops the parse where it is met rather than entering the tree as something else.
//!    A *deleted* arm therefore fails loudly on the first token of that shape.
//! 2. **`tests/lossless_x_kind_map.rs` walks every token that the lexer gives** and asserts the image
//!    of each by name, so a *wrong* arm — the failure mode a panic cannot see — is red there.
//! 3. **That file also pins the lexer enum's cardinality** through its discriminants, so a variant
//!    added to `LosslessTokenKind` is a test failure rather than a silent widening of the
//!    wildcard.

use smear_lexer::graphqlx::lossless::{LosslessToken, LosslessTokenKind as Kind};

use crate::graphqlx::kinds::SyntaxKind as K;

/// The kind a token enters the tree as.
///
/// # Panics
///
/// On a token this mapper does not name. The lexer gives none as it stands.
#[inline]
pub fn token_kind<S>(token: &LosslessToken<S>) -> u16 {
  in_tree(token.kind()).raw()
}

/// [`token_kind`] as the tree's profile wants it. A token's text decides nothing in this dialect.
pub(super) fn mapper(kind: Kind, _: &str) -> u16 {
  in_tree(kind).raw()
}

/// The arms are in the order in which the kind space declares its token images. The one place where
/// three share a right-hand side is the line-terminator fold that this module's page describes.
fn in_tree(kind: Kind) -> K {
  match kind {
    // ---- Token images, non-trivia ----
    Kind::Asterisk => K::Asterisk,
    Kind::At => K::At,
    Kind::Dollar => K::Dollar,
    Kind::FatArrow => K::FatArrow,
    Kind::LAngle => K::LAngle,
    Kind::RAngle => K::RAngle,
    Kind::LParen => K::LParen,
    Kind::RParen => K::RParen,
    Kind::Spread => K::Spread,
    Kind::Colon => K::Colon,
    Kind::Equal => K::Equal,
    Kind::LBracket => K::LBracket,
    Kind::RBracket => K::RBracket,
    Kind::LBrace => K::LBrace,
    Kind::RBrace => K::RBrace,
    Kind::Pipe => K::Pipe,
    Kind::Bang => K::Bang,
    Kind::Ampersand => K::Ampersand,
    Kind::Plus => K::Plus,
    Kind::Minus => K::Minus,
    Kind::PathSeparator => K::PathSeparator,
    Kind::Tilde => K::Tilde,
    Kind::DotDot => K::DotDot,
    Kind::Caret => K::Caret,
    Kind::Identifier => K::Name,
    Kind::Float => K::Float,
    Kind::Int => K::Int,
    Kind::InlineString => K::InlineString,
    Kind::BlockString => K::BlockString,
    Kind::Slash => K::Slash,
    Kind::Percent => K::Percent,
    Kind::Shl => K::Shl,
    Kind::Char => K::Char,
    Kind::Shr => K::Shr,
    Kind::Separator => K::Separator,
    Kind::PrefixedString => K::PrefixedString,

    // ---- Trivia token images ----
    Kind::Bom => K::Bom,
    Kind::Comma => K::Comma,
    Kind::Space => K::Space,
    Kind::Tab => K::Tab,
    // The 3 -> 1 fold, and the only one. `K::CarriageReturn` and `K::CarriageReturnAndNewline` do
    // not exist and must not be added: the three forms stay distinguishable through the token's
    // text, and adding them would break the space's 131-kind pin.
    Kind::Newline => K::Newline,
    Kind::CarriageReturn => K::Newline,
    Kind::CarriageReturnAndNewline => K::Newline,
    Kind::Comment => K::Comment,

    // A wildcard that gave a kind would give a token without an arm a real image, and nothing behind
    // it could tell that from a correct parse.
    other => panic!(
      "the graphqlx lexer emits {other:?} and this mapper names no image for it; add an arm rather \
       than letting the wildcard classify it"
    ),
  }
}
