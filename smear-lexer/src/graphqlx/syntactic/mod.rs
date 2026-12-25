use core::{fmt, marker::PhantomData};

use derive_more::{IsVariant, TryUnwrap, Unwrap};

use tokora::{
  punct::{
    Ampersand, Asterisk, At, Caret, CloseAngle, CloseBrace, CloseBracket, CloseParen, Colon, Comma,
    Dollar, DoubleColon, Equal, Exclamation, FatArrow, Hyphen, OpenAngle, OpenBrace, OpenBracket,
    OpenParen, Percent, Pipe, Plus, ShiftLeft, ShiftRight, Slash, Spread, Tilde,
  },
  state::RecursionLimitExceeded,
  utils::DowncastRef,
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

/// The grammar of all numbers and of the `-` in front of them, which reads what the quick scan does
/// not take.
pub(crate) mod number;

mod scan;

#[cfg(test)]
mod tests;

#[cfg(test)]
mod refusal_tests;

#[cfg(test)]
mod items_tests;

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
/// ```
/// use smear_lexer::{
///   Tokens,
///   graphqlx::syntactic::{SyntacticLexer, SyntacticToken},
/// };
///
/// // The blanks are no tokens.
/// let tokens: Vec<_> = Tokens::<SyntacticLexer>::new("Edge < T >")
///   .map(|item| item.data.expect_token("the text is lexed"))
///   .collect();
/// assert_eq!(
///   tokens,
///   [
///     SyntacticToken::Identifier("Edge"),
///     SyntacticToken::LAngle,
///     SyntacticToken::Identifier("T"),
///     SyntacticToken::RAngle,
///   ],
/// );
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

// `SyntacticToken`'s public `Token` surface — the lexer's `Token`
// associated type, one generic impl over every source flavor. `S: Slice<'a>`
// supplies the `Char` for the frozen `Error` type (str/HipStr/Utf8Bytes -> char,
// &[u8]/Bytes/HipByt -> u8).

impl<'a, S> tokora::Token<'a> for SyntacticToken<S>
where
  S: tokora::Slice<'a> + Clone + 'a,
{
  type Kind = SyntacticTokenKind;
  type Error = error::LexerErrors<S::Char, RecursionLimitExceeded>;

  /// `Unbounded`: what decides a token of this vocabulary can lie behind its end. In `-.5` the `-`
  /// is a token of its own as long as nothing but `-.` has been read, and `-.5` is one float.
  ///
  /// [`SyntacticLexer`] does not ask this. It says with each item how far it looked for that one. A
  /// lexer that is made over this vocabulary by other means may, so it is what holds for all of them.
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
impl fmt::Display for SyntacticTokenKind {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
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

/// The lexer of GraphQLx's significant tokens over a source `S`: a `str`, a `[u8]`, or one of the
/// backings that the crate's features add.
///
/// It is a name, and has no value. What it does is one function from a source, a place and a
/// [state](SyntacticState) to an item, which a parser's input calls. [`Tokens`](crate::Tokens)
/// lexes a whole source with it:
///
/// ```
/// use smear_lexer::{Tokens, graphqlx::syntactic::SyntacticLexer};
///
/// let mut tokens = Tokens::<SyntacticLexer>::new("~::geo::Point # a path");
/// let item = tokens.nth(2).expect("there are five");
/// assert_eq!(tokens.text(&item.span), "geo");
/// assert_eq!(tokens.count(), 2);
/// ```
///
/// A bracket that opens more levels than the state allows ends the lexing: it is given as an error,
/// and [`Tokens::halt`](crate::Tokens::halt) names its place.
pub struct SyntacticLexer<'inp, S: ?Sized = str>(PhantomData<fn(&'inp S)>);

impl<S: ?Sized> fmt::Debug for SyntacticLexer<'_, S> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("SyntacticLexer")
  }
}
