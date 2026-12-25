use core::ops::Range;

use derive_more::{IsVariant, TryUnwrap, Unwrap};

use tokora::{
  Lexer, SimpleSpan, Slice, Source, Token,
  lexer::{FromLogos, LogosLexer},
  punct::{
    Ampersand, Asterisk, At, Caret, CloseAngle, CloseBrace, CloseBracket, CloseParen, Colon, Comma,
    Dollar, DoubleColon, Equal, Exclamation, FatArrow, Hyphen, OpenAngle, OpenBrace, OpenBracket,
    OpenParen, Percent, Pipe, Plus, ShiftLeft, ShiftRight, Slash, Spread, Tilde,
  },
  state::RecursionLimitExceeded,
  utils::{CharLen, DowncastRef},
};

use crate::{
  LitComplexBlockStr, LitComplexInlineStr, LitPlainBlockStr, LitPlainInlineStr,
  error::{BadStateError, UnterminatedSpreadOperatorError},
  graphqlx::error::{LexerError, LexerErrorData, LexerErrors, TouchedLiteral},
  skip_block_str_from_bytes, skip_inline_str_simd,
  string_lexer::{
    DelegateStringError, DelegatedRefusal,
    byte_str::{ByteStr, ByteStrBody},
    char_literal::{CharBody, CharLiteral},
  },
  utf8::IllFormedUtf8,
};

use self::number::{NumberLexerToken, NumberState};

use crate::simd::{
  Delegated, LexFailure, LexedToken, LogosSourceOf, NumberKind, ScannedNumber, memchr_newline,
  scan_identifier, scan_number, skip_ws_and_comma,
};

/// `b`, weighted as rarely true. `core::hint::unlikely` is unstable, and this is the spelling
/// `cold_path`'s documentation gives for it.
#[inline(always)]
const fn unlikely(b: bool) -> bool {
  if b {
    core::hint::cold_path();
  }
  b
}

/// Whether the `.` that `bytes` begins with begins a number with no integer part, as the number
/// grammars read one: `(?&frac)(?&exp)?`, a `.` and a run of digits and `_` that holds a digit, or
/// `(?&hex_frac)(?&hex_exp)`, a `.`, a run of hexadecimal digits and `_` that holds a digit, and an
/// exponent: `p` or `P`, a sign or none, and a run of digits and `_` that holds a digit.
///
/// One pass, each byte read once. It answers yes at a digit before any hexadecimal letter, or at
/// the exponent's first digit, so a yes has read only bytes the number's token takes. A no has
/// read the whole candidate: the run of hexadecimal digits and `_`, and after a `p` its sign and
/// the exponent's run of `_`. The `.` is then refused alone, and the tokens after it take that
/// run, so each of its bytes is read twice in all: here, and by the token that takes it.
fn dot_begins_a_fraction(bytes: &[u8]) -> bool {
  let mut at = 1;
  // Whether a hexadecimal letter has ended the run of digits and `_` a decimal fraction reads,
  // and whether the run holds a hexadecimal digit.
  let (mut letter, mut hex) = (false, false);
  while let Some(&byte) = bytes.get(at) {
    match byte {
      b'0'..=b'9' if !letter => return true,
      b'0'..=b'9' => hex = true,
      b'a'..=b'f' | b'A'..=b'F' => {
        letter = true;
        hex = true;
      }
      b'_' => {}
      _ => break,
    }
    at += 1;
  }
  if !hex || !matches!(bytes.get(at), Some(b'p' | b'P')) {
    return false;
  }
  at += 1;
  if matches!(bytes.get(at), Some(b'+' | b'-')) {
    at += 1;
  }
  while let Some(&byte) = bytes.get(at) {
    match byte {
      b'0'..=b'9' => return true,
      b'_' => at += 1,
      _ => break,
    }
  }
  false
}

// The four whitespace bytes without the comma, which inside a `const { … }` block with no `<`
// open is the token `Separator`. GraphQL's lexer never calls it.
memspan::skip_class! {
  fn skip_ws(bytes = [b' ', b'\t', b'\r', b'\n']);
}

// The nesting ceiling and the budget that carries it, surfaced beside the lexer they govern.
// This position used to hold `DEFAULT_RECURSION_LIMIT = 500`, a constant that only restated
// tokora's inherited default and named no decision; smear issue #61 replaced it with one that is
// derived, and with the type whose `Default` actually delivers it.
pub use crate::limits::{MAX_NESTING_DEPTH, SyntacticLimits};

pub use state::SyntacticState;

mod state;

use super::{
  super::{LitBlockStr, LitInlineStr},
  ContextualKeyword, LitChar, LitFloat, LitInt, LitPrefixedStr, StrPrefix, error,
};

/// The focused GraphQLx number sub-lexer the SIMD lexer delegates malformed and
/// sign-ambiguous numbers to; see [`number::NumberToken`].
pub(crate) mod number;

mod scan;

#[cfg(test)]
mod tests;

#[cfg(test)]
mod error_parity_tests;

#[cfg(test)]
mod bump_parity_tests;

#[cfg(test)]
mod trait_parity_tests;

#[cfg(test)]
mod utf8_tests;

#[cfg(test)]
mod comment_utf8_tests;

#[cfg(test)]
mod diagnostic_tests;

#[cfg(test)]
mod string_bounds_tests;

/// The error data type for lexing based on syntactic token with `char` source.
pub type SyntacticLexerErrorData = error::LexerErrorData<char, RecursionLimitExceeded>;
/// The error type for lexing based on syntactic token with `char` source.
pub type SyntacticLexerError = error::LexerError<char, RecursionLimitExceeded>;
/// A collection of errors for syntactic token with `char` source.
pub type SyntacticLexerErrors = error::LexerErrors<char, RecursionLimitExceeded>;

/// A syntactic token for GraphQLx lexing that only includes syntactically significant tokens.
///
/// This token type is optimized for high-performance parsing by **excluding trivia** (whitespace,
/// comments, and commas). It provides minimal memory footprint and fast lexing, making it ideal
/// for GraphQL servers, query execution, and other performance-critical applications.
///
/// # Ignored Tokens (Trivia)
///
/// The following tokens are automatically skipped during lexing and will NOT appear in the token stream:
/// - **Whitespace**: spaces, tabs, newlines, carriage returns
/// - **Comments**: `# ...` (from `#` to end of line)
/// - **Commas**: `,`, outside a `const { … }` block, and inside one while a `<` is open
/// - **Byte Order Mark (BOM)**: `\u{FEFF}`
///
/// These trivia tokens are defined by the lexer's skip pattern and are discarded during tokenization.
/// Inside a block, from a [`SyntacticState`] that has entered one, a comma with no `<` open is the
/// token [`Separator`](Self::Separator).
///
/// # Use Cases
///
/// - **GraphQL servers**: Fast query parsing without formatting overhead
/// - **Query execution**: Minimal token stream for performance-critical paths
/// - **Schema compilation**: Efficient type system parsing
/// - **Production systems**: Where formatting preservation is not required
///
/// # Comparison with [`LosslessToken`](super::lossless::LosslessToken)
///
/// | Feature | `SyntacticToken` | [`LosslessToken`](super::lossless::LosslessToken) |
/// |---------|------------------|----------------------------------------------|
/// | Whitespace | ❌ Skipped | ✅ Preserved |
/// | Comments | ❌ Skipped | ✅ Preserved |
/// | Commas, outside a block | ❌ Skipped | ✅ Preserved |
/// | Performance | ⚡ Fast | 🐢 Slower |
/// | Use case | Servers, execution | Formatters, linters, IDEs |
///
/// # Example
///
/// ```rust,ignore
/// use smear::lexer::graphqlx::syntactic::{SyntacticLexer, SyntacticToken};
/// use tokora::Lexer;
///
/// let source = "query { user { id } }";
/// let mut lexer = SyntacticLexer::new(source);
///
/// // Only syntactically significant tokens appear in the stream:
/// // Identifier("query"), LBrace, Identifier("user"), LBrace, Identifier("id"), RBrace, RBrace
/// // (whitespace is automatically skipped)
/// while let Some(token) = lexer.lex() {
///   // ...
/// }
/// ```
///
/// # Generic Over Source Type
///
/// `SyntacticToken<S>` is generic over the source type `S`, allowing zero-copy parsing:
/// - `SyntacticToken<&str>` - For borrowed string sources
/// - `SyntacticToken<&[u8]>` - For byte slice sources
/// - `SyntacticToken<bytes::Bytes>` - For shared ownership with cheap cloning
#[derive(
  Copy, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash, IsVariant, Unwrap, TryUnwrap,
)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum SyntacticToken<S> {
  /// Asterisk `*` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Asterisk,
  /// Ampersand `&` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Ampersand,
  /// At `@` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  At,
  /// Right angle bracket `>` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RAngle,
  /// Right curly brace `}` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RBrace,
  /// Right square bracket `]` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RBracket,
  /// Right parenthesis `)` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RParen,
  /// Dot `.` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Colon,
  /// Dollar `$` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Dollar,
  /// Equal `=` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Equal,
  /// Exclamation mark `!` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Bang,
  /// Left angle bracket `<` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LAngle,
  /// Left curly brace `{` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LBrace,
  /// Left square bracket `[` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LBracket,
  /// Left parenthesis `(` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LParen,
  /// Pipe `|` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Pipe,
  /// Fat arrow `=>` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  FatArrow,
  /// Spread operator `...` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Spread,
  /// Plus `+` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Plus,
  /// Minus `-` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Minus,
  /// Path separator `::` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  PathSeparator,
  /// Tilde `~` token, the sigil of a path's package root `~::`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Tilde,
  /// Dot-dot `..` token, the sigil of a path's parent-module root `..::`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  DotDot,
  /// Caret `^` token, the sigil of a path's dependency root `^::`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Caret,
  /// Slash `/` token, the division operator
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Slash,
  /// Percent `%` token, the remainder operator
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Percent,
  /// Shift-left `<<` token, one token wherever it is written
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Shl,
  /// Shift-right `>>` token, which only a lexer inside a `const { … }` block makes, where no `<`
  /// is open
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Shr,
  /// Separator `,` token, which only a lexer inside a `const { … }` block makes, where no `<` is
  /// open
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Separator,
  /// Identifier token
  Identifier(S),
  /// Float literal token
  LitFloat(LitFloat<S>),
  /// Int literal token
  LitInt(LitInt<S>),
  /// Inline string token
  LitInlineStr(LitInlineStr<S>),
  /// Block string token
  LitBlockStr(LitBlockStr<S>),
  /// Character literal token
  LitChar(LitChar<S>),
  /// Prefixed string token, `b"…"` or `i"…"`, which only a lexer inside a `const { … }` block
  /// makes
  LitPrefixedStr(LitPrefixedStr<S>),
}

impl<S> SyntacticToken<S> {
  /// Returns the kind of the token.
  #[inline]
  pub const fn kind(&self) -> SyntacticTokenKind {
    match self {
      Self::Identifier(_) => SyntacticTokenKind::Identifier,
      Self::LitInt(_) => SyntacticTokenKind::Int,
      Self::LitFloat(_) => SyntacticTokenKind::Float,
      Self::LitInlineStr(_) => SyntacticTokenKind::InlineString,
      Self::LitBlockStr(_) => SyntacticTokenKind::BlockString,
      Self::Dollar => SyntacticTokenKind::Dollar,
      Self::LParen => SyntacticTokenKind::LParen,
      Self::RParen => SyntacticTokenKind::RParen,
      Self::Spread => SyntacticTokenKind::Spread,
      Self::Colon => SyntacticTokenKind::Colon,
      Self::Equal => SyntacticTokenKind::Equal,
      Self::At => SyntacticTokenKind::At,
      Self::LBracket => SyntacticTokenKind::LBracket,
      Self::RBracket => SyntacticTokenKind::RBracket,
      Self::LBrace => SyntacticTokenKind::LBrace,
      Self::RBrace => SyntacticTokenKind::RBrace,
      Self::Pipe => SyntacticTokenKind::Pipe,
      Self::Bang => SyntacticTokenKind::Bang,
      Self::Ampersand => SyntacticTokenKind::Ampersand,
      Self::LAngle => SyntacticTokenKind::LAngle,
      Self::RAngle => SyntacticTokenKind::RAngle,
      Self::FatArrow => SyntacticTokenKind::FatArrow,
      Self::Plus => SyntacticTokenKind::Plus,
      Self::Minus => SyntacticTokenKind::Minus,
      Self::PathSeparator => SyntacticTokenKind::PathSeparator,
      Self::Tilde => SyntacticTokenKind::Tilde,
      Self::DotDot => SyntacticTokenKind::DotDot,
      Self::Caret => SyntacticTokenKind::Caret,
      Self::Asterisk => SyntacticTokenKind::Asterisk,
      Self::Slash => SyntacticTokenKind::Slash,
      Self::Percent => SyntacticTokenKind::Percent,
      Self::Shl => SyntacticTokenKind::Shl,
      Self::LitChar(_) => SyntacticTokenKind::Char,
      Self::Shr => SyntacticTokenKind::Shr,
      Self::Separator => SyntacticTokenKind::Separator,
      Self::LitPrefixedStr(_) => SyntacticTokenKind::PrefixedString,
    }
  }
}

impl<S> From<SyntacticToken<S>> for SyntacticTokenKind {
  #[inline]
  fn from(token: SyntacticToken<S>) -> Self {
    SyntacticTokenKind::from(&token)
  }
}

impl<S> From<&SyntacticToken<S>> for SyntacticTokenKind {
  #[inline]
  fn from(token: &SyntacticToken<S>) -> Self {
    token.kind()
  }
}

// `SyntacticToken`'s public `Token` surface — the SIMD lexer's `Token`
// associated type, one generic impl over every source flavor. `S: Slice<'a>`
// supplies the `Char` for the frozen `Error` type (str/HipStr/Utf8Bytes -> char,
// &[u8]/Bytes/HipByt -> u8).

impl<'a, S> tokora::Token<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
{
  type Kind = SyntacticTokenKind;
  type Error = error::LexerErrors<S::Char, RecursionLimitExceeded>;

  /// `Unbounded`, because `WithinSpan` is FALSIFIED for this vocabulary.
  ///
  /// Items here are decided by a scanner that probes past the span it emits — the number path
  /// runs a `logos` DFA, which backtracks to the last accepting prefix after probing past it —
  /// and this grammar has a gap that backtrack falls into: over `-.5` truncated at `k = 2`, `-`
  /// is an accepting rule of its own, `-.` is accepted by nothing, and `-.5` is one float, so
  /// the prefix `-.` commits an item at `0..1` the complete parse does not have.
  /// `tokora::conformance::Harness::run_partial` reports it as `split k=2: a non-final prefix
  /// drain yielded 1 items but the complete parse has only 0 ending strictly before the cut`.
  ///
  /// This crate's own scanner never reads the const — it is a hand-written `Lexer` and answers
  /// through [`read_frontier`](tokora::Lexer::read_frontier) — so what this line is for is any
  /// *other* adapter over this vocabulary. It therefore has to say what `read_frontier` says,
  /// and it does.
  const SCAN_LOOKAHEAD: tokora::ScanLookahead = tokora::ScanLookahead::Unbounded;

  #[inline(always)]
  fn kind(&self) -> Self::Kind {
    self.kind()
  }

  #[inline(always)]
  fn is_trivia(&self) -> bool {
    false
  }
}

impl<'a, S> tokora::token::IdentifierToken<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
{
  #[inline(always)]
  fn is_identifier(&self) -> bool {
    matches!(self, Self::Identifier(_))
  }
}

impl<'a, S> tokora::token::KeywordToken<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
  SyntacticToken<S>: DowncastRef<ContextualKeyword>,
{
  #[inline(always)]
  fn keyword(&self) -> Option<&'static str> {
    self.downcast_ref().map(ContextualKeyword::as_str)
  }
}

impl<'a, S> tokora::token::LitToken<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
  SyntacticToken<S>: DowncastRef<ContextualKeyword>,
{
  // GraphQLx preserves the integer radix in the `LitInt` payload, so each radix
  // predicate inspects the payload variant rather than merely the token variant.
  // `is_integer_literal`/`is_numeric_literal` stay derived from these leaves.
  #[inline(always)]
  fn is_decimal_literal(&self) -> bool {
    matches!(self, Self::LitInt(LitInt::Decimal(_)))
  }

  #[inline(always)]
  fn is_hexadecimal_literal(&self) -> bool {
    matches!(self, Self::LitInt(LitInt::Hex(_)))
  }

  #[inline(always)]
  fn is_binary_literal(&self) -> bool {
    matches!(self, Self::LitInt(LitInt::Binary(_)))
  }

  #[inline(always)]
  fn is_octal_literal(&self) -> bool {
    matches!(self, Self::LitInt(LitInt::Octal(_)))
  }

  // GraphQLx has both decimal and hexadecimal floats; the latter reports through
  // `is_hex_float_literal`, which tokora keeps separate from `is_float_literal`.
  #[inline(always)]
  fn is_float_literal(&self) -> bool {
    matches!(self, Self::LitFloat(LitFloat::Decimal(_)))
  }

  #[inline(always)]
  fn is_hex_float_literal(&self) -> bool {
    matches!(self, Self::LitFloat(LitFloat::Hex(_)))
  }

  #[inline(always)]
  fn is_string_literal(&self) -> bool {
    matches!(self, Self::LitInlineStr(_) | Self::LitBlockStr(_))
  }

  #[inline(always)]
  fn is_inline_string_literal(&self) -> bool {
    matches!(self, Self::LitInlineStr(_))
  }

  #[inline(always)]
  fn is_multiline_string_literal(&self) -> bool {
    matches!(self, Self::LitBlockStr(_))
  }

  // `'a'`.
  #[inline(always)]
  fn is_char_literal(&self) -> bool {
    matches!(self, Self::LitChar(_))
  }

  // Only the `b` prefix. The `i` prefix makes an id, which is not a byte string and, as tokora
  // keeps the plain strings apart from their sibling families, not a plain string either.
  #[inline(always)]
  fn is_byte_string_literal(&self) -> bool {
    matches!(self, Self::LitPrefixedStr(lit) if matches!(lit.prefix(), StrPrefix::Bytes))
  }

  // Tokora has no predicate for an id string `i"…"`, so `is_literal` names it here, beside what
  // the trait's default names, which it must still answer for.
  #[inline(always)]
  fn is_literal(&self) -> bool {
    matches!(self, Self::LitPrefixedStr(_))
      || self.is_numeric_literal()
      || self.is_string_literal()
      || self.is_char_literal()
      || self.is_byte_string_literal()
      || self.is_boolean_literal()
      || self.is_null_literal()
  }

  #[inline(always)]
  fn is_true_literal(&self) -> bool {
    self.downcast_ref() == Some(ContextualKeyword::True)
  }

  #[inline(always)]
  fn is_false_literal(&self) -> bool {
    self.downcast_ref() == Some(ContextualKeyword::False)
  }

  #[inline(always)]
  fn is_null_literal(&self) -> bool {
    self.downcast_ref() == Some(ContextualKeyword::Null)
  }
}

impl<'a, S> tokora::token::PunctuatorToken<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
{
  #[inline(always)]
  fn open_angle() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::LAngle)
  }

  #[inline(always)]
  fn close_angle() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::RAngle)
  }

  #[inline(always)]
  fn open_brace() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::LBrace)
  }

  #[inline(always)]
  fn close_brace() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::RBrace)
  }

  #[inline(always)]
  fn open_paren() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::LParen)
  }

  #[inline(always)]
  fn close_paren() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::RParen)
  }

  #[inline(always)]
  fn open_bracket() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::LBracket)
  }

  #[inline(always)]
  fn close_bracket() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::RBracket)
  }

  #[inline(always)]
  fn at() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::At)
  }

  #[inline(always)]
  fn asterisk() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Asterisk)
  }

  #[inline(always)]
  fn ampersand() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Ampersand)
  }

  #[inline(always)]
  fn colon() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Colon)
  }

  #[inline(always)]
  fn dollar() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Dollar)
  }

  #[inline(always)]
  fn equal() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Equal)
  }

  #[inline(always)]
  fn exclamation() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Bang)
  }

  #[inline(always)]
  fn minus() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Minus)
  }

  #[inline(always)]
  fn pipe() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Pipe)
  }

  #[inline(always)]
  fn plus() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Plus)
  }

  #[inline(always)]
  fn fat_arrow() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::FatArrow)
  }

  #[inline(always)]
  fn double_colon() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::PathSeparator)
  }

  #[inline(always)]
  fn spread() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Spread)
  }

  #[inline(always)]
  fn tilde() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Tilde)
  }

  #[inline(always)]
  fn caret() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Caret)
  }

  #[inline(always)]
  fn slash() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Slash)
  }

  #[inline(always)]
  fn percent() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Percent)
  }

  #[inline(always)]
  fn shl() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Shl)
  }

  #[inline(always)]
  fn shr() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Shr)
  }

  /// The comma that is a token: `Separator`, which a lexer makes inside a `const { … }` block
  /// alone. Outside one a comma is skipped, as GraphQL's is.
  #[inline(always)]
  fn comma() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Separator)
  }
}

/// The kind of a [`SyntacticToken`], without the associated source data.
///
/// This enum represents the type of a token without carrying the actual source slice,
/// making it useful for pattern matching and token classification without dealing with
/// the generic source type parameter.
#[derive(Copy, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
#[repr(u16)]
#[non_exhaustive]
pub enum SyntacticTokenKind {
  /// Identifier token
  Identifier,
  /// Int literal token
  Int,
  /// Float literal token
  Float,
  /// Inline string token
  InlineString,
  /// Block string token
  BlockString,
  /// Dollar `$` token
  Dollar,
  /// Fat arrow `=>` token
  FatArrow,
  /// Left angle bracket `<` token
  LAngle,
  /// Right angle bracket `>` token
  RAngle,
  /// Left parenthesis `(` token
  LParen,
  /// Right parenthesis `)` token
  RParen,
  /// Spread operator `...` token
  Spread,
  /// Colon `:` token
  Colon,
  /// Equal `=` token
  Equal,
  /// Asterisk `*` token
  Asterisk,
  /// At `@` token
  At,
  /// Left square bracket `[` token
  LBracket,
  /// Right square bracket `]` token
  RBracket,
  /// Left curly brace `{` token
  LBrace,
  /// Right curly brace `}` token
  RBrace,
  /// Pipe `|` token
  Pipe,
  /// Bang `!` token
  Bang,
  /// Ampersand `&` token
  Ampersand,
  /// Plus `+` token
  Plus,
  /// Minus `-` token
  Minus,
  /// Path separator `::` token
  PathSeparator,
  /// Tilde `~` token
  Tilde,
  /// Dot-dot `..` token
  DotDot,
  /// Caret `^` token
  Caret,
  /// Slash `/` token
  Slash,
  /// Percent `%` token
  Percent,
  /// Shift-left `<<` token
  Shl,
  /// Character literal token
  Char,
  /// Shift-right `>>` token
  Shr,
  /// Separator `,` token
  Separator,
  /// Prefixed string token
  PrefixedString,
}

macro_rules! into_token_kind {
  ($($ty:ident::$kind:ident),* $(,)?) => {
    $(
      impl<S, C, Lang: ?Sized> From<$ty<S, C, Lang>> for SyntacticTokenKind {
        #[inline(always)]
        fn from(_: $ty<S, C, Lang>) -> Self {
          Self::$kind
        }
      }
    )*
  };
}

into_token_kind!(
  Asterisk::Asterisk,
  Ampersand::Ampersand,
  At::At,
  Caret::Caret,
  OpenAngle::LAngle,
  CloseAngle::RAngle,
  OpenBrace::LBrace,
  CloseBrace::RBrace,
  OpenParen::LParen,
  CloseParen::RParen,
  OpenBracket::LBracket,
  CloseBracket::RBracket,
  Colon::Colon,
  Dollar::Dollar,
  DoubleColon::PathSeparator,
  Equal::Equal,
  Exclamation::Bang,
  FatArrow::FatArrow,
  Hyphen::Minus,
  Pipe::Pipe,
  Plus::Plus,
  Spread::Spread,
  Tilde::Tilde,
  Slash::Slash,
  Percent::Percent,
  ShiftLeft::Shl,
  ShiftRight::Shr,
  Comma::Separator,
);

/// The kind as a diagnostic names what it found: punctuation in backticks, and every class as a
/// bare noun — "name", "integer", "string" — because it follows "unexpected" in a message.
impl core::fmt::Display for SyntacticTokenKind {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Identifier => f.write_str("name"),
      Self::Int => f.write_str("integer"),
      Self::Float => f.write_str("float"),
      Self::InlineString => f.write_str("string"),
      Self::BlockString => f.write_str("block string"),
      Self::Dollar => f.write_str("`$`"),
      Self::FatArrow => f.write_str("`=>`"),
      Self::LAngle => f.write_str("`<`"),
      Self::RAngle => f.write_str("`>`"),
      Self::LParen => f.write_str("`(`"),
      Self::RParen => f.write_str("`)`"),
      Self::Spread => f.write_str("`...`"),
      Self::Colon => f.write_str("`:`"),
      Self::Equal => f.write_str("`=`"),
      Self::Asterisk => f.write_str("`*`"),
      Self::At => f.write_str("`@`"),
      Self::LBracket => f.write_str("`[`"),
      Self::RBracket => f.write_str("`]`"),
      Self::LBrace => f.write_str("`{`"),
      Self::RBrace => f.write_str("`}`"),
      Self::Pipe => f.write_str("`|`"),
      Self::Bang => f.write_str("`!`"),
      Self::Ampersand => f.write_str("`&`"),
      Self::Plus => f.write_str("`+`"),
      Self::Minus => f.write_str("`-`"),
      Self::PathSeparator => f.write_str("`::`"),
      Self::Tilde => f.write_str("`~`"),
      Self::DotDot => f.write_str("`..`"),
      Self::Caret => f.write_str("`^`"),
      Self::Slash => f.write_str("`/`"),
      Self::Percent => f.write_str("`%`"),
      Self::Shl => f.write_str("`<<`"),
      Self::Char => f.write_str("character"),
      Self::Shr => f.write_str("`>>`"),
      Self::Separator => f.write_str("`,`"),
      Self::PrefixedString => f.write_str("string"),
    }
  }
}

/// SIMD layer over the GraphQLx syntactic lexer. Streaming, single-pass, one
/// token per call.
///
/// Construct with [`SyntacticLexer::new`] or
/// [`SyntacticLexer::with_state`], then call
/// [`lex`](Lexer::lex) in a loop until it returns `None`.
///
/// Malformed / sign-ambiguous numbers delegate to the focused `NumberToken`
/// grammar (see `delegate_number_to_logos`) and malformed strings to
/// `string_lexer` (see `delegate_string_error`), each by constructing a fresh
/// sub-lexer over the full source and bumping it to the current cursor rather
/// than reusing one across calls; the unterminated-spread and unknown-byte
/// errors are emitted inline in [`lex`](Lexer::lex).
pub struct SyntacticLexer<'inp, S: ?Sized = str> {
  src: &'inp S,
  /// Current scan position. Advanced by trivia-skip, comment-skip, and each
  /// token scan. Never exposed directly — callers see `last_span`.
  cursor: usize,
  /// Span of the most recently lexed token, valid or error. Updated on every
  /// return path so `span()`/`slice()` report the current token exactly like
  /// `LogosLexer`, including an error token.
  last_span: SimpleSpan,
  /// Span of the most recently returned error token, if any.
  last_error_span: Option<SimpleSpan>,
  state: SyntacticState,
}

impl<'inp, S> Lexer<'inp> for SyntacticLexer<'inp, S>
where
  SyntacticToken<S::Slice<'inp>>:
    Token<'inp, Error = LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>>,
  S: Source<usize>
    + AsRef<LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>>
    + DelegateStringError<Char = <S::Slice<'inp> as Slice<'inp>>::Char>
    + ?Sized,
  S::Slice<'inp>: AsRef<[u8]>,
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>: FromLogos<'inp>,
  LogosLexer<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>: Lexer<
      'inp,
      State = NumberState,
      Source = LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>,
      Token = NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>,
      Offset = usize,
    >,
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>:
    Token<'inp, Error = LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>>,
  <S::Slice<'inp> as Slice<'inp>>::Char: CharLen + CharBody + ByteStrBody,
{
  type State = SyntacticState;

  type Source = S;

  type Token = SyntacticToken<S::Slice<'inp>>;

  type Span = SimpleSpan;

  type Offset = usize;

  /// `Unbounded`: this scanner cannot bound what deciding an item probed.
  ///
  /// The number path delegates to a `LogosLexer` over this module's private `number`
  /// vocabulary, and `logos` exposes no probe frontier — so the honest answer here is the
  /// conservative one for the same reason the bundled adapter's is.
  ///
  /// `SpanEnd` — which would keep the pre-`read_frontier` holdback bit for bit — was measured and
  /// is false: over `-.5` truncated at `k = 2`, `-` is an accepting rule of its own, `-.` is
  /// accepted by nothing, and `-.5` is one float, so the prefix commits an item at `0..1` the
  /// complete parse does not have. `tokora::conformance::Harness::run_partial` reports it as an
  /// extra item at `split k=2`, in both dialects.
  ///
  /// The cost lands on a `Partial` consumer alone: every item is withheld until the stream is
  /// sealed. Every door this workspace ships is `Complete`, where there is no holdback.
  #[inline(always)]
  fn read_frontier(&self) -> tokora::ReadFrontier<Self::Offset> {
    tokora::ReadFrontier::Unbounded
  }

  #[inline(always)]
  fn new(src: &'inp Self::Source) -> Self {
    Self::with_state(src, Self::State::default())
  }

  #[inline(always)]
  fn with_state(src: &'inp Self::Source, state: Self::State) -> Self {
    Self {
      src,
      cursor: 0,
      last_span: SimpleSpan::const_new(0, 0),
      last_error_span: None,
      state,
    }
  }

  #[inline(always)]
  fn check(&self) -> Result<(), <Self::Token as tokora::Token<'inp>>::Error> {
    self.state.check().map_err(Into::into)
  }

  #[inline(always)]
  fn state(&self) -> &Self::State {
    &self.state
  }

  #[inline(always)]
  fn state_mut(&mut self) -> &mut Self::State {
    &mut self.state
  }

  #[inline(always)]
  fn into_state(self) -> Self::State {
    self.state
  }

  #[inline(always)]
  fn source(&self) -> &'inp Self::Source {
    self.src
  }

  #[inline(always)]
  fn span(&self) -> Self::Span {
    self.last_span
  }

  #[inline(always)]
  fn slice(&self) -> <Self::Source as Source<Self::Offset>>::Slice<'inp> {
    self
      .src
      .slice(self.last_span.start_ref()..self.last_span.end_ref())
      .unwrap()
  }

  #[inline(always)]
  fn lex(&mut self) -> Option<Result<Self::Token, <Self::Token as tokora::Token<'inp>>::Error>> {
    // Every item is built in the loop this inlines. Nothing the loop calls out of line answers an
    // item or a token: one that comes whole out of a callee's answer brings the seven bytes after
    // its tag, and tokora's drivers then carry them for every token. So both instances are inlined
    // here, and the state is asked once which one lexes this item.
    if unlikely(!self.state.plain()) {
      return self.lex_body::<false>();
    }
    self.lex_body::<true>()
  }

  /// Extend the current token's end by `n`, mirroring `logos::Lexer::bump`:
  /// the span start is kept while the end — and `cursor`, which always tracks
  /// the last token's end after a lex — grow by `n`, so `span()`/`slice()`
  /// include the bumped bytes. The new end is then validated as a source
  /// boundary.
  ///
  /// # Panics
  ///
  /// Panics with `"Invalid Lexer bump"` if the new end is not a boundary of
  /// the source — past its byte length, or (for `str` sources) in the middle
  /// of a UTF-8 code point — exactly as `logos::Lexer::bump` does.
  #[inline(always)]
  fn bump(&mut self, n: &Self::Offset) {
    let new_end = self.last_span.end() + *n;
    self.last_span = SimpleSpan::new(self.last_span.start(), new_end);
    self.cursor = new_end;
    assert!(self.src.is_boundary(new_end), "Invalid Lexer bump");
  }
}

// The lexing loop, with the trait impl's bound set and one constant more. `lex` runs the plain
// instance outside a block with the brackets open within the ceiling, and the other wherever a
// block lexes otherwise or the depth is over the ceiling. Both are this one text, so they cannot
// drift apart.
//
// `DelegateStringError`, `NumberLexerToken`, `CharBody` and `ByteStrBody` are crate-internal; they
// appear here only as bounds on private methods, never as nameable API, so silence
// `private_bounds` rather than widen their visibility.
#[allow(private_bounds)]
impl<'inp, S> SyntacticLexer<'inp, S>
where
  SyntacticToken<S::Slice<'inp>>:
    Token<'inp, Error = LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>>,
  S: Source<usize>
    + AsRef<LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>>
    + DelegateStringError<Char = <S::Slice<'inp> as Slice<'inp>>::Char>
    + ?Sized,
  S::Slice<'inp>: AsRef<[u8]>,
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>: FromLogos<'inp>,
  LogosLexer<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>: Lexer<
      'inp,
      State = NumberState,
      Source = LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>,
      Token = NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>,
      Offset = usize,
    >,
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>:
    Token<'inp, Error = LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>>,
  <S::Slice<'inp> as Slice<'inp>>::Char: CharLen + CharBody + ByteStrBody,
{
  /// The lexing loop: one item from the cursor.
  ///
  /// `PLAIN` says that the state was outside a `const { … }` block, with the brackets open within
  /// the ceiling, when `lex` asked. Nothing the loop lexes enters a block, and only a bracket that
  /// opens moves the depth up, so that instance asks the state nothing of a block and checks the
  /// depth only after such a bracket. The other asks the state whether it is inside a block at
  /// each place a block lexes otherwise: the skip before a token, `-`, `<`, `>`, the braces, a
  /// comma, and a name touching a quote. Inside a block the count of open `<` is read from the
  /// state at each of those places, and every item is checked against the ceiling.
  #[allow(clippy::type_complexity)]
  #[inline(always)]
  fn lex_body<const PLAIN: bool>(
    &mut self,
  ) -> Option<
    Result<
      SyntacticToken<S::Slice<'inp>>,
      LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>,
    >,
  > {
    // Post-token recursion gate, mirroring `LogosLexer::lex`: after a token is
    // scanned it re-checks the limiter and, while the depth is over the limit,
    // yields the recursion error in the token's place. The conversion is
    // `RecursionLimitExceeded.into()` (span `0..0`), matching Logos's
    // `extras.check().map_err(Into::into)` byte-for-byte — deliberately not
    // `bad_state(span, e)`, which is the *increase-bracket* handler's error
    // (and stays inside `increase_recursion!`). Below the default limit the
    // check always passes, so every existing stream is unchanged.
    //
    // The plain instance's depth was within the ceiling when `lex` asked, and only a bracket that
    // opens moves it up, after which `increase_recursion!` checks: there the gate cannot refuse,
    // and is not asked.
    macro_rules! finish {
      ($this:ident, $token:expr) => {
        if PLAIN {
          Ok($token)
        } else {
          match $this.state.check() {
            Ok(()) => Ok($token),
            Err(e) => Err($this.over_recursion_limit(e)),
          }
        }
      };
    }

    // Emit a single-byte punctuation token. `token_start` is the loop-local
    // variable captured from the enclosing scope.
    macro_rules! emit_punct {
      ($this:ident: $token_start:expr, $expr:expr) => {{
        $this.cursor += 1;
        $this.last_span = SimpleSpan::new($token_start, $this.cursor);
        finish!($this, $expr)
      }};
    }

    // Emit a two-byte punctuation token (`::`, `=>`, `..`).
    macro_rules! emit_punct2 {
      ($this:ident: $token_start:expr, $expr:expr) => {{
        $this.cursor += 2;
        $this.last_span = SimpleSpan::new($token_start, $this.cursor);
        finish!($this, $expr)
      }};
    }

    macro_rules! decrease_recursion {
      ($this:ident: $token_start:expr, $expr:expr) => {{
        $this.cursor += 1;
        $this.last_span = SimpleSpan::new($token_start, $this.cursor);
        $this.state.decrease_depth();
        finish!($this, $expr)
      }};
    }

    macro_rules! increase_recursion {
      ($this:ident: $token_start:expr, $expr:expr) => {{
        $this.cursor += 1;
        let span = SimpleSpan::new($token_start, $this.cursor);
        $this.state.increase_depth();
        match $this.state.check() {
          Ok(()) => {
            $this.last_span = span;
            Ok($expr)
          }
          Err(e) => {
            $this.last_span = span;
            Err($this.bad_state_error(span, e))
          }
        }
      }};
    }

    loop {
      // Inside a block with no `<` open a comma is a token, so the skip leaves it.
      if !PLAIN && unlikely(self.state.in_const_block() && self.state.open_angles() == 0) {
        self.skip_ws();
      } else {
        self.skip_ws_and_comma();
      }

      let token_start = self.cursor;
      // Both `None` exits below are EOF. Mirror `LogosLexer`, whose span resets
      // to `cursor..cursor` (EOF..EOF) once `next()` returns `None` — including
      // after the trailing trivia/comments the loop just skipped — so that after
      // EOF `span()`/`slice()` report the empty EOF span and a post-EOF `bump`
      // grows from EOF, not the stale last token.
      let Some(src) = self.src.slice(&token_start..) else {
        self.last_span = SimpleSpan::new(self.cursor, self.cursor);
        return None;
      };
      if src.is_empty() {
        self.last_span = SimpleSpan::new(self.cursor, self.cursor);
        return None;
      }

      let bytes = src.as_ref();
      let b0 = bytes[0];
      match b0 {
        b'a'..=b'z' | b'A'..=b'Z' | b'_' => {
          let len = scan_identifier(bytes);
          // Inside a block a name touching a quote is a prefix: one byte's peek.
          if !PLAIN
            && unlikely(self.state.in_const_block())
            && matches!(bytes.get(len), Some(b'"' | b'\''))
          {
            return Some(match self.prefixed(token_start, len)? {
              Ok(literal) => finish!(self, SyntacticToken::LitPrefixedStr(literal)),
              Err(errors) => Err(errors),
            });
          }
          self.cursor += len;
          self.last_span = SimpleSpan::new(token_start, self.cursor);
          let ident = self.src.slice(&token_start..&(token_start + len))?;
          return Some(finish!(self, SyntacticToken::Identifier(ident)));
        }
        // Radix numbers (decimal / hex / binary / octal, plus decimal and hex
        // floats) are delegated whole to the focused `NumberToken` grammar. `-`
        // joins them: a `-` directly followed by a digit or `.` is the sign of a
        // negative literal (`-5` -> `Decimal("-5")`, `-.5` -> a
        // missing-integer-part float), while a bare `-` is `Minus`. Logos
        // resolves that by longest match; the fast path cannot without
        // re-deriving the number grammar, so `-` always delegates and
        // `NumberToken` returns the correct single token either way (its
        // `#[token("-")] Minus` arm covers the bare operator).
        // Inside a block no number carries a sign: `-` is always the operator.
        b'-' if !PLAIN && unlikely(self.state.in_const_block()) => {
          return Some(emit_punct!(self: token_start, SyntacticToken::Minus));
        }
        b'0'..=b'9' | b'-' => match scan_number(bytes) {
          // Valid *decimal* int/float: emit inline, byte-identical to what the
          // delegated grammar produces (`NumberToken::Decimal`/`Float` map to
          // `LitInt`/`LitFloat::Decimal`), skipping the Logos round-trip.
          // `finish!` applies the same per-token recursion check the ident fast
          // path uses, so deep-nesting behaviour matches. Everything the scanner
          // refuses — radix `0x`/`0b`/`0o`, hex floats, a bare `-` (`Minus`), a
          // `.`-led / empty-integer float, leading zeros, illegal suffixes —
          // returns `None` and delegates, preserving parity for those cases.
          Some(ScannedNumber {
            kind: NumberKind::Int,
            len,
          }) => {
            self.cursor += len;
            self.last_span = SimpleSpan::new(token_start, self.cursor);
            let slice = self.src.slice(&token_start..&(token_start + len))?;
            return Some(finish!(
              self,
              SyntacticToken::LitInt(LitInt::Decimal(slice))
            ));
          }
          Some(ScannedNumber {
            kind: NumberKind::Float,
            len,
          }) => {
            self.cursor += len;
            self.last_span = SimpleSpan::new(token_start, self.cursor);
            let slice = self.src.slice(&token_start..&(token_start + len))?;
            return Some(finish!(
              self,
              SyntacticToken::LitFloat(LitFloat::Decimal(slice))
            ));
          }
          None => {
            return self
              .delegate_number_to_logos(token_start, !PLAIN && self.state.in_const_block());
          }
        },
        b'*' => return Some(emit_punct!(self: token_start, SyntacticToken::Asterisk)),
        b'&' => return Some(emit_punct!(self: token_start, SyntacticToken::Ampersand)),
        b'@' => return Some(emit_punct!(self: token_start, SyntacticToken::At)),
        b'$' => return Some(emit_punct!(self: token_start, SyntacticToken::Dollar)),
        b'!' => return Some(emit_punct!(self: token_start, SyntacticToken::Bang)),
        b'|' => return Some(emit_punct!(self: token_start, SyntacticToken::Pipe)),
        b'+' => return Some(emit_punct!(self: token_start, SyntacticToken::Plus)),
        b'~' => return Some(emit_punct!(self: token_start, SyntacticToken::Tilde)),
        b'^' => return Some(emit_punct!(self: token_start, SyntacticToken::Caret)),
        b'/' => return Some(emit_punct!(self: token_start, SyntacticToken::Slash)),
        b'%' => return Some(emit_punct!(self: token_start, SyntacticToken::Percent)),
        b'(' => return Some(increase_recursion!(self: token_start, SyntacticToken::LParen)),
        b'[' => return Some(increase_recursion!(self: token_start, SyntacticToken::LBracket)),
        b'{' => {
          // A brace clears the count of open `<`, inside a block.
          if !PLAIN && unlikely(self.state.in_const_block()) {
            self.state.clear_angles();
          }
          return Some(increase_recursion!(self: token_start, SyntacticToken::LBrace));
        }
        // `<<` is one token by longest match, and a shift opens nothing: it steps no tally.
        b'<' if bytes.get(1) == Some(&b'<') => {
          return Some(emit_punct2!(self: token_start, SyntacticToken::Shl));
        }
        b'<' => {
          // Inside a block a lone `<` is counted as it steps the tally, before the tally's check.
          if !PLAIN && unlikely(self.state.in_const_block()) {
            self.state.open_angle();
          }
          return Some(increase_recursion!(self: token_start, SyntacticToken::LAngle));
        }
        b')' => return Some(decrease_recursion!(self: token_start, SyntacticToken::RParen)),
        b']' => return Some(decrease_recursion!(self: token_start, SyntacticToken::RBracket)),
        b'}' => {
          if !PLAIN && unlikely(self.state.in_const_block()) {
            self.state.clear_angles();
          }
          return Some(decrease_recursion!(self: token_start, SyntacticToken::RBrace));
        }
        b'>' => {
          if !PLAIN && unlikely(self.state.in_const_block()) {
            // With no `<` open, `>>` is a shift, which steps no tally; a `>` alone is the stray
            // closer it is outside a block. With one open, the `>` closes it.
            if self.state.open_angles() == 0 {
              if bytes.get(1) == Some(&b'>') {
                return Some(emit_punct2!(self: token_start, SyntacticToken::Shr));
              }
            } else {
              self.state.close_angle();
            }
          }
          return Some(decrease_recursion!(self: token_start, SyntacticToken::RAngle));
        }
        // Inside a block with no `<` open the skip left the comma: it is the token `Separator`.
        b',' if !PLAIN && unlikely(self.state.in_const_block()) => {
          return Some(emit_punct!(self: token_start, SyntacticToken::Separator));
        }
        // Two-byte punctuation: peek one byte so `::`/`=>` win over the
        // single-byte `:`/`=`, replicating Logos's longest match.
        b':' => {
          if bytes.get(1) == Some(&b':') {
            return Some(emit_punct2!(self: token_start, SyntacticToken::PathSeparator));
          }
          return Some(emit_punct!(self: token_start, SyntacticToken::Colon));
        }
        b'=' => {
          if bytes.get(1) == Some(&b'>') {
            return Some(emit_punct2!(self: token_start, SyntacticToken::FatArrow));
          }
          return Some(emit_punct!(self: token_start, SyntacticToken::Equal));
        }
        // Spread / dot-dot / unterminated-spread / `.`-led float: load b1 lazily — only
        // paid when b0 == b'.'. Longest match: `...` is the spread, `..` the parent-module
        // sigil, so `....` is `...` then a stray `.` and `.....` is `...` then `..`.
        b'.' => {
          if bytes.starts_with(b"...") {
            self.cursor += 3;
            self.last_span = SimpleSpan::new(token_start, self.cursor);
            return Some(finish!(self, SyntacticToken::Spread));
          }
          if bytes.starts_with(b"..") {
            return Some(emit_punct2!(self: token_start, SyntacticToken::DotDot));
          }
          // `.` immediately followed by a digit (e.g. `.5`) is a decimal Float
          // literal missing its integer part, not a spread operator — the
          // focused `NumberToken`'s Float regex (`-?(frac)(exp)?`) matches it
          // and reports the exact "missing integer part" error (plus any chained
          // suffix error), so hand the whole token to it rather than
          // mis-emitting an unterminated-spread-operator error.
          //
          // The lossless grammar's longest match reads `._5` and `.ap1` as numbers too, a fraction
          // whose first digit is not the byte after the `.`, inside a block and outside one alike:
          // the dispatch follows it in both.
          if matches!(bytes.get(1), Some(b'0'..=b'9')) || dot_begins_a_fraction(bytes) {
            return self
              .delegate_number_to_logos(token_start, !PLAIN && self.state.in_const_block());
          }
          // A lone `.` (or `.` before any non-digit) is an unterminated spread
          // operator — the same error the full grammar's `#[token(".")]` arm
          // built, emitted inline here for whatever `Char` this source uses.
          self.cursor += 1;
          let span = SimpleSpan::new(token_start, self.cursor);
          self.last_span = span;
          self.last_error_span = Some(span);
          let err = LexerErrors::<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>::unterminated_spread_operator(span);
          return Some(Err(err));
        }
        b'#' => {
          // As for string literals: a byte source's comment must be UTF-8 and a text source's
          // already is, so the const picks the scanner.
          let refused = if <S as DelegateStringError>::UTF8 {
            self.skip_comment::<false>()
          } else {
            self.skip_comment::<true>()
          };
          if let Some(errs) = refused {
            // `skip_comment` consumed the whole comment, and the error token is all of it; each
            // error carries its own sequence's span.
            self.last_span = SimpleSpan::new(token_start, self.cursor);
            self.last_error_span = Some(self.last_span);
            return Some(Err(errs));
          }
          continue;
        }
        // Block strings (`"""…"""`): valid literals emit via the SIMD
        // scanner (structural twin of the inline-string arm below, with `3`
        // for the opening `"""` where inline uses `1`); an unterminated or
        // ill-formed body delegates the whole token to Logos so the error is
        // built for whatever `Char` this source uses.
        b'"' if bytes.starts_with(b"\"\"\"") => {
          // A byte source's string literal must be UTF-8 and a text source's already is: the
          // const picks the scanner, so each monomorphization keeps one of the two.
          let scanned = if <S as DelegateStringError>::UTF8 {
            skip_block_str_from_bytes::<false>(&bytes[3..])
          } else {
            skip_block_str_from_bytes::<true>(&bytes[3..])
          };
          match scanned {
            Ok(lit) => {
              let consumed = *lit.source_ref(); // content + closing `"""`
              self.cursor += 3 + consumed; // 3 = opening `"""`
              self.last_span = SimpleSpan::new(token_start, self.cursor);
              let slice = self.src.slice(&token_start..&self.cursor).unwrap();
              let block = match lit {
                LitBlockStr::Plain(_) => LitBlockStr::Plain(LitPlainBlockStr::new(slice)),
                LitBlockStr::Complex(c) => LitBlockStr::Complex(LitComplexBlockStr::new(
                  slice,
                  c.num_escaped_triple_quotes(),
                  c.has_cr_terminators(),
                  c.leading_blank_lines(),
                  c.trailing_blank_lines(),
                  c.common_indent(),
                  c.total_lines(),
                  c.required_capacity(),
                )),
              };
              return Some(finish!(self, SyntacticToken::LitBlockStr(block)));
            }
            Err(_) => return self.delegate_string_error(token_start, true),
          }
        }
        b'"' if !bytes.starts_with(b"\"\"\"") => {
          match bytes.get(1).copied() {
            Some(b'"') => {
              // Empty inline string "".
              self.cursor += 2;
              self.last_span = SimpleSpan::new(token_start, self.cursor);
              let slice = self.src.slice(&token_start..&self.cursor).unwrap();
              return Some(finish!(
                self,
                SyntacticToken::LitInlineStr(LitInlineStr::Plain(LitPlainInlineStr::new(slice)))
              ));
            }
            None => {
              // Lone `"` at end of input — an unterminated inline string.
              // Route it through the inline string sub-lexer so the
              // `unterminated_inline_string` error is built for whatever `Char`
              // this source uses.
              return self.delegate_string_error(token_start, false);
            }
            Some(_) => {
              // As for block strings: the const picks the scanner.
              let scanned = if <S as DelegateStringError>::UTF8 {
                skip_inline_str_simd::<false>(token_start + 1, &bytes[1..])
              } else {
                skip_inline_str_simd::<true>(token_start + 1, &bytes[1..])
              };
              match scanned {
                Ok(lit) => {
                  let consumed = *lit.source_ref();
                  self.cursor += 1 + consumed;
                  self.last_span = SimpleSpan::new(token_start, self.cursor);
                  let slice = self.src.slice(&token_start..&self.cursor).unwrap();
                  let inline = match lit {
                    LitInlineStr::Plain(_) => LitInlineStr::Plain(LitPlainInlineStr::new(slice)),
                    LitInlineStr::Complex(c) => {
                      LitInlineStr::Complex(LitComplexInlineStr::new(slice, c.required_capacity()))
                    }
                  };
                  return Some(finish!(self, SyntacticToken::LitInlineStr(inline)));
                }
                // Any anomaly delegates the whole token to the inline string
                // sub-lexer (`string_lexer::inline`) rather than re-deriving the
                // error here.
                Err(_) => return self.delegate_string_error(token_start, false),
              }
            }
          }
        }
        // A `char` literal, read to its closing `'` or its line's end by the reader the lossless
        // lexer shares, its body by the inline string's sub-lexer for this source's alphabet. A
        // refused literal is one error token over everything it holds.
        b'\'' => {
          let after: &[u8] = bytes.get(1..).unwrap_or_default();
          let CharLiteral { len, read } =
            <<S::Slice<'inp> as Slice<'inp>>::Char as CharBody>::read_char_literal(
              after,
              token_start,
            );
          self.cursor += len;
          let span = SimpleSpan::new(token_start, self.cursor);
          self.last_span = span;
          match read {
            Ok(value) => {
              let slice = self.src.slice(&token_start..&self.cursor)?;
              return Some(finish!(
                self,
                SyntacticToken::LitChar(LitChar::new(slice, value))
              ));
            }
            Err(refusal) => {
              self.last_error_span = Some(span);
              return Some(Err(error::char_refusal(refusal, span)));
            }
          }
        }
        0xEF if bytes.starts_with(b"\xEF\xBB\xBF") => {
          self.cursor += 3;
          continue;
        }
        // Unknown byte: no fast path claims it, and no slow-path grammar
        // (numbers, strings) applies. Decode the first char at the cursor and
        // emit an `UnknownLexeme` error byte-identical to the full grammar's
        // Logos `default_error` (`graphqlx/handlers/{str,slice}.rs`): the char,
        // a `token_start..token_start + char_len` span, and `token_start` as
        // the position. The `unexpected_eoi` branch of `default_error` is
        // unreachable here — the loop's empty-source check above already
        // returned `None` for an empty slice, so `iter().next()` is always
        // `Some`.
        _ => {
          let ch = self.src.slice(&token_start..)?.iter().next()?;
          let len = ch.char_len();
          let span = SimpleSpan::new(token_start, token_start + len);
          self.cursor = token_start + len;
          self.last_span = span;
          self.last_error_span = Some(span);
          return Some(Err(LexerErrors::from(LexerError::unknown_char(
            span,
            ch,
            token_start,
          ))));
        }
      }
    }
  }

  /// A name touching a quote inside a block: one item over the name, `name_len` bytes from
  /// `token_start`, and the literal after it. `b` or `i` before a string makes a prefixed string,
  /// and any other name before a string, or any name before a `char` literal, the reserved
  /// prefix's refusal, whose record holds the literal's own errors after its own when the literal
  /// is refused too. Kept out of line: it is the block's alone, and a name is the commonest token.
  #[allow(clippy::type_complexity)]
  #[cold]
  #[inline(never)]
  fn prefixed(
    &mut self,
    token_start: usize,
    name_len: usize,
  ) -> Option<
    Result<
      LitPrefixedStr<S::Slice<'inp>>,
      LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>,
    >,
  > {
    let quote = token_start + name_len;
    let rest = self.src.slice(&token_start..)?;
    let bytes: &[u8] = rest.as_ref();
    let prefix = match bytes.get(..name_len) {
      Some(b"b") => Some(StrPrefix::Bytes),
      Some(b"i") => Some(StrPrefix::Id),
      _ => None,
    };
    let char_literal = bytes.get(name_len) == Some(&b'\'');
    let block = !char_literal
      && bytes
        .get(name_len..)
        .is_some_and(|literal: &[u8]| literal.starts_with(b"\"\"\""));
    let after: &[u8] = bytes.get(name_len + 1..).unwrap_or_default();

    // Where the literal ends, and its refusal when it is refused.
    let (end, refused) = if char_literal {
      let CharLiteral { len, read } =
        <<S::Slice<'inp> as Slice<'inp>>::Char as CharBody>::read_char_literal(after, quote);
      (quote + len, read.err().map(TouchedLiteral::Char))
    } else if prefix == Some(StrPrefix::Bytes) && !block {
      let ByteStr { len, read } =
        <<S::Slice<'inp> as Slice<'inp>>::Char as ByteStrBody>::read_byte_str(after, quote);
      (quote + len, read.err().map(TouchedLiteral::String))
    } else {
      match self.string_at(quote, block) {
        Ok(end) => (end, None),
        Err(DelegatedRefusal { errors, end }) => (end, Some(TouchedLiteral::String(errors))),
      }
    };

    self.cursor = end;
    let span = SimpleSpan::new(token_start, end);
    self.last_span = span;
    match (prefix, char_literal, refused) {
      (Some(prefix), false, None) => {
        let slice = self.src.slice(&quote..&end)?;
        Some(Ok(LitPrefixedStr::new(prefix, block, slice)))
      }
      (prefix, char_literal, refused) => {
        self.last_error_span = Some(span);
        Some(Err(error::prefixed_refusal(
          span,
          prefix.is_none() || char_literal,
          refused,
        )))
      }
    }
  }

  /// Where the string literal whose opening quote is at `quote` ends, a block string when `block`,
  /// read as the dispatch reads a string: by the scanners, and a refused literal by the string
  /// sub-lexer, whose refusal this answers.
  #[inline(always)]
  fn string_at(
    &self,
    quote: usize,
    block: bool,
  ) -> Result<usize, DelegatedRefusal<<S::Slice<'inp> as Slice<'inp>>::Char>> {
    let Some(rest) = self.src.slice(&quote..) else {
      return Err(self.src.delegate_string_error(quote, block));
    };
    let bytes: &[u8] = rest.as_ref();
    if block {
      let body = bytes.get(3..).unwrap_or_default();
      let scanned = if <S as DelegateStringError>::UTF8 {
        skip_block_str_from_bytes::<false>(body)
      } else {
        skip_block_str_from_bytes::<true>(body)
      };
      return match scanned {
        Ok(lit) => Ok(quote + 3 + *lit.source_ref()),
        Err(_) => Err(self.src.delegate_string_error(quote, true)),
      };
    }
    match bytes.get(1) {
      Some(b'"') => Ok(quote + 2),
      None => Err(self.src.delegate_string_error(quote, false)),
      Some(_) => {
        let body = bytes.get(1..).unwrap_or_default();
        let scanned = if <S as DelegateStringError>::UTF8 {
          skip_inline_str_simd::<false>(quote + 1, body)
        } else {
          skip_inline_str_simd::<true>(quote + 1, body)
        };
        match scanned {
          Ok(lit) => Ok(quote + 1 + *lit.source_ref()),
          Err(_) => Err(self.src.delegate_string_error(quote, false)),
        }
      }
    }
  }
}

// This block needs almost the trait impl's bound set — everything except
// `Span = SimpleSpan` and `S::Slice<'inp>: AsRef<[u8]>`, neither of which
// `delegate_number_to_logos` touches (it builds `SimpleSpan` directly and reads
// the wrapped Logos lexer's own span, never `Self::Span` or `.as_bytes()`).
// Its return type names the concrete `SyntacticToken`/`Error` types. Every caller
// is inside `lex()` above, where the trait impl's full bound set already holds,
// so this is never more restrictive in practice than the trait impl.
//
// `NumberLexerToken` is a crate-internal delegation adapter (`pub(crate)`); it
// appears here only as a bound on a private method, never as nameable API, so
// silence `private_bounds` rather than widen the type's visibility.
#[allow(private_bounds)]
impl<'inp, S> SyntacticLexer<'inp, S>
where
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>: FromLogos<'inp>,
  LogosLexer<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>: Lexer<
      'inp,
      State = NumberState,
      Source = LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>,
      Token = NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>,
      Offset = usize,
    >,
  NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>:
    Token<'inp, Error = LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>>,
  S: Source<usize>
    + AsRef<LogosSourceOf<'inp, NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>>
    + ?Sized,
{
  /// Cold, out-of-line constructor for the recursion-limit error a token
  /// emission yields when the depth is over the limit (the `finish!` gate's
  /// error arm). Marked `#[cold]` + `#[inline(never)]` so the never-taken
  /// (under-the-limit) error construction is not inlined into the hot `lex()`
  /// at each of its emission sites — the fast path is then just the inlined
  /// `state.check()` branch. Mirrors the GraphQL lexer's helper of the same name.
  #[cold]
  #[inline(never)]
  fn over_recursion_limit(
    &mut self,
    e: RecursionLimitExceeded,
  ) -> LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded> {
    self.last_error_span = Some(self.last_span);
    e.into()
  }

  /// Cold, out-of-line constructor for the over-limit error emitted by the
  /// increase-bracket path (`increase_recursion!`): `LexerError::bad_state(span,
  /// e)`, the bracket handler's own error shape, rather than the plain
  /// `RecursionLimitExceeded.into()` the post-token `finish!` gate uses. Kept
  /// `#[cold]` + `#[inline(never)]` for the same reason as
  /// [`Self::over_recursion_limit`].
  #[cold]
  #[inline(never)]
  fn bad_state_error(
    &mut self,
    span: SimpleSpan,
    e: RecursionLimitExceeded,
  ) -> LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded> {
    self.last_error_span = Some(span);
    LexerError::bad_state(span, e).into()
  }

  /// Delegate the malformed / sign-ambiguous number opening at `token_start`
  /// (== `self.cursor`, prior to any mutation for this token) to the focused
  /// [`NumberToken`] grammar — the number-only slice of the full grammar's
  /// `#[regex]`/`#[token]` arms, calling the same frozen handlers — rather than
  /// rebuilding the whole `SyntacticToken` grammar.
  ///
  /// The number, `-`, and `.`-led-float arms route here. GraphQLx has no
  /// valid-number fast path, so a *valid* literal is produced by the delegated
  /// grammar too (mapped with its original source slice); a bare `-` before a
  /// non-digit returns `NumberToken::Minus` -> `SyntacticToken::Minus`; every
  /// anomaly (leading `0x`/`0o`/`0b` with no digits, an illegal suffix, an empty
  /// fraction/exponent, a `.`-led float missing its integer part, ...) returns
  /// the exact error. `NumberLexerToken`'s `Error` is this lexer's error type,
  /// so the [`Delegated::Error`] arm needs no conversion. The sub-lexer is lent the limits and
  /// `in_block`, a flag, never the block's word, and only the limits' depth is folded back: nothing
  /// it runs moves the ceiling.
  // The return type mirrors `Lexer::lex`'s own `Option<Result<Token, Error>>`
  // shape; clippy can't see through the associated-type projections, so silence
  // its type-complexity lint here.
  #[allow(clippy::type_complexity)]
  #[inline(always)]
  fn delegate_number_to_logos(
    &mut self,
    token_start: usize,
    in_block: bool,
  ) -> Option<
    Result<
      SyntacticToken<S::Slice<'inp>>,
      LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>,
    >,
  > {
    match crate::simd::delegate_to_logos::<NumberLexerToken<<S::Slice<'inp> as Slice<'inp>>::Char>>(
      self.src.as_ref(),
      self.cursor,
      NumberState::new(self.state.limits(), in_block),
    )? {
      Delegated::Token(LexedToken { token, end, state }) => {
        let number = token.into_number_token();
        let slice = self.src.slice(&token_start..&end)?;
        self.cursor = end;
        self.last_span = SimpleSpan::new(token_start, end);
        self.state.set_depth(state.limits().depth());
        Some(Ok(number.into_syntactic_token(slice)))
      }
      Delegated::Error(LexFailure { error, span }) => {
        self.cursor = span.end();
        self.last_span = span;
        self.last_error_span = Some(span);
        Some(Err(error))
      }
    }
  }
}

// Bounds mirror the trait impl's, minus the Logos machinery this path never
// touches (it never builds a `LogosLexer`), plus the `DelegateStringError`
// predicate the string sub-lexer delegation needs — always satisfiable, since
// `ScanPrimitive` is `str`/`[u8]`. As with `delegate_number_to_logos`, every
// caller is inside `lex()`, where the trait impl's full bound set (which now
// includes this predicate) already holds.
//
// `DelegateStringError` is a crate-internal delegation detail (`pub(crate)`);
// it appears here only as a bound on a private method, never as nameable API,
// so silence `private_bounds` rather than widen the trait's visibility.
#[allow(private_bounds)]
impl<'inp, S> SyntacticLexer<'inp, S>
where
  S: Source<usize> + ?Sized + DelegateStringError<Char = <S::Slice<'inp> as Slice<'inp>>::Char>,
{
  /// Delegate the malformed string literal opening at `token_start` directly to
  /// the `string_lexer` `lex_*` code — the same path the full grammar reaches
  /// through its `#[token("\"")]` / `#[token("\"\"\"")]` arms — instead of
  /// rebuilding the whole `SyntacticToken` grammar.
  ///
  /// `block` picks the `"""` (block) vs `"` (inline) carrier. Valid strings are
  /// emitted by the SIMD fast path and never reach here, so the delegated lexer
  /// always yields errors; each is wrapped in a `String` [`LexerErrorData`] with
  /// span `token_start..end` — byte-identical to the error token the full
  /// grammar produced — and `cursor`/`last_span`/`last_error_span` are folded
  /// exactly as [`delegate_number_to_logos`]'s [`Delegated::Error`] arm does.
  ///
  /// [`delegate_number_to_logos`]: Self::delegate_number_to_logos
  #[allow(clippy::type_complexity)]
  #[inline(always)]
  fn delegate_string_error(
    &mut self,
    token_start: usize,
    block: bool,
  ) -> Option<
    Result<
      SyntacticToken<S::Slice<'inp>>,
      LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>,
    >,
  > {
    let DelegatedRefusal { errors, end } = self.src.delegate_string_error(token_start, block);
    let span = SimpleSpan::new(token_start, end);
    self.cursor = end;
    self.last_span = span;
    self.last_error_span = Some(span);
    Some(Err(LexerErrors::from(LexerError::new(
      span,
      LexerErrorData::String(errors),
    ))))
  }
}

impl<S: ?Sized> SyntacticLexer<'_, S> {
  /// Span of the most recently returned error token, or `None` if no error
  /// has been returned yet.
  #[inline(always)]
  pub fn error_span(&self) -> Option<SimpleSpan> {
    self.last_error_span
  }
}

impl<'inp, S: Source<usize> + ?Sized> SyntacticLexer<'inp, S>
where
  S::Slice<'inp>: AsRef<[u8]>,
{
  /// Skip the single-byte trivia class (space, tab, CR, LF, comma) at the
  /// cursor. Comment bodies and the UTF-8 BOM are handled in the dispatch loop
  /// so this stays a single SIMD scan.
  #[inline(always)]
  fn skip_ws_and_comma(&mut self) {
    let Some(rest) = self.src.slice(&self.cursor..) else {
      return;
    };
    let n = skip_ws_and_comma(rest.as_ref());
    self.cursor += n;
  }

  /// Skip the four whitespace bytes at the cursor, and stop at a comma: inside a `const { … }`
  /// block with no `<` open a comma is the token `Separator`.
  #[inline(always)]
  fn skip_ws(&mut self) {
    let Some(rest) = self.src.slice(&self.cursor..) else {
      return;
    };
    let n = skip_ws(rest.as_ref());
    self.cursor += n;
  }

  /// Skip a `#…\n|\r` comment body. Cursor is positioned at the `#`, and moves to the line
  /// terminator, or to the end of input.
  ///
  /// `CHECK_UTF8` is `true` for a byte source, whose comments must be well-formed UTF-8
  /// (smear#251), and `false` for a text source, which pays nothing for it. With `true` the one
  /// scan that finds the terminator also checks the body, and an ill-formed body is still skipped
  /// whole: the answer is one `UnknownLexeme` per sequence [`IllFormedUtf8`] yields, up to
  /// sixteen, and one `Omitted` counting the rest, built by
  /// [`refuse_comment`](Self::refuse_comment). Mirrors the GraphQL lexer's of the same name.
  #[inline(always)]
  fn skip_comment<const CHECK_UTF8: bool>(
    &mut self,
  ) -> Option<LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded>> {
    let rest = self.src.slice(&self.cursor..)?;
    if !CHECK_UTF8 {
      let len = match memchr_newline(rest.as_ref()) {
        Some(n) => n,       // stop AT the newline; loop eats it next
        None => rest.len(), // unterminated -> EOF
      };
      self.cursor += len;
      return None;
    }

    // The body starts after the `#`.
    let mut walk = IllFormedUtf8::comment(&rest.as_ref()[1..]);
    match walk.next() {
      None => {
        self.cursor += 1 + walk.body_len();
        None
      }
      Some(first) => Some(self.refuse_comment(first, walk)),
    }
  }

  /// Refuse a comment whose body is not well-formed UTF-8, and move the cursor to the comment's
  /// end: its line terminator, or the end of input.
  ///
  /// `first` is the first ill-formed sequence `walk` yielded, and the rest of `walk` yields the
  /// others, all relative to the body, which starts one byte past the `#` at the cursor. Each of
  /// the first sixteen becomes an `UnknownLexeme` at its sequence's span, carrying the source's own
  /// unit at the sequence's first byte, read as the unknown-byte arm reads one, and one `Omitted`
  /// counts the rest. Out of line and cold, so the `#` arm's hot path stays the scan and one
  /// branch.
  #[cold]
  #[inline(never)]
  fn refuse_comment(
    &mut self,
    first: Range<usize>,
    mut walk: IllFormedUtf8<'_, true>,
  ) -> LexerErrors<<S::Slice<'inp> as Slice<'inp>>::Char, RecursionLimitExceeded> {
    let body = self.cursor + 1;
    let src = &self.src;
    let sequences = core::iter::once(first).chain(walk.by_ref()).map(|bad| {
      let start = body + bad.start;
      let ch = src
        .slice(&start..)
        .and_then(|tail| tail.iter().next())
        .expect("an ill-formed sequence starts at a byte of the source");
      (SimpleSpan::new(start, body + bad.end), ch)
    });
    let errs = LexerErrors::ill_formed_comment(sequences);
    self.cursor = body + walk.body_len();
    errs
  }
}
