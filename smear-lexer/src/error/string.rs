use std::borrow::Cow;

use derive_more::{AsMut, AsRef, Deref, DerefMut, From, Into, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  error::{UnexpectedEnd, UnexpectedLexeme},
  utils::{CowStr, Lexeme, PositionedChar},
};

type Span = SimpleSpan;

use crate::hints::{LineTerminatorHint, LitStrDelimiterHint, UnpairedSurrogateHint};

use super::{LengthError, LexemeErrors, SyntaxErrorKind};

#[derive(Debug, Default, Copy, Clone, PartialEq, Eq, Hash)]
enum InvalidUnicodeHexDigitsRepr<Char = char> {
  #[default]
  Zero,
  One(PositionedChar<Char>),
  Two([PositionedChar<Char>; 2]),
  Three([PositionedChar<Char>; 3]),
  Four([PositionedChar<Char>; 4]),
}

impl<Char> InvalidUnicodeHexDigitsRepr<Char> {
  #[inline(always)]
  const fn len(&self) -> usize {
    match self {
      Self::Zero => 0,
      Self::One(_) => 1,
      Self::Two(_) => 2,
      Self::Three(_) => 3,
      Self::Four(_) => 4,
    }
  }

  #[inline(always)]
  fn bump(&mut self, n: usize) -> &mut Self {
    match self {
      Self::Zero => {}
      Self::One(a) => {
        a.bump_position(&n);
      }
      Self::Two([a, b]) => {
        a.bump_position(&n);
        b.bump_position(&n);
      }
      Self::Three([a, b, c]) => {
        a.bump_position(&n);
        b.bump_position(&n);
        c.bump_position(&n);
      }
      Self::Four([a, b, c, d]) => {
        a.bump_position(&n);
        b.bump_position(&n);
        c.bump_position(&n);
        d.bump_position(&n);
      }
    }
    self
  }

  #[inline(always)]
  fn push(&mut self, ch: PositionedChar<Char>) {
    *self = match core::mem::take(self) {
      Self::Zero => Self::One(ch),
      Self::One(a) => Self::Two([a, ch]),
      Self::Two([a, b]) => Self::Three([a, b, ch]),
      Self::Three([a, b, c]) => Self::Four([a, b, c, ch]),
      Self::Four(_) => {
        panic!("InvalidUnicodeHexDigits can only hold up to 4 digits, tried to push a 5th");
      }
    };
  }
}

/// A container designed for storing between `1..=4` invalid unicode hex digits.
///
/// - For fixed-width unicode escapes (\uXXXX), we allow up to 4 digits.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidUnicodeHexDigits<Char = char>(InvalidUnicodeHexDigitsRepr<Char>);

impl<Char> Default for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn default() -> Self {
    Self(InvalidUnicodeHexDigitsRepr::Zero)
  }
}

impl<Char> From<PositionedChar<Char>> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn from(c: PositionedChar<Char>) -> Self {
    Self(InvalidUnicodeHexDigitsRepr::One(c))
  }
}

impl<Char> From<[PositionedChar<Char>; 2]> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn from(c: [PositionedChar<Char>; 2]) -> Self {
    Self(InvalidUnicodeHexDigitsRepr::Two(c))
  }
}

impl<Char> From<[PositionedChar<Char>; 3]> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn from(c: [PositionedChar<Char>; 3]) -> Self {
    Self(InvalidUnicodeHexDigitsRepr::Three(c))
  }
}

impl<Char> From<[PositionedChar<Char>; 4]> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn from(c: [PositionedChar<Char>; 4]) -> Self {
    Self(InvalidUnicodeHexDigitsRepr::Four(c))
  }
}

impl<Char> InvalidUnicodeHexDigits<Char> {
  /// Returns the length of the invalid unicode sequence.
  ///
  /// The returned length will be in the range of `1..=4`.
  #[inline(always)]
  pub const fn len(&self) -> usize {
    self.0.len()
  }

  /// Returns `true` if the length of the invalid unicode sequence is empty.
  #[inline(always)]
  pub const fn is_empty(&self) -> bool {
    matches!(self.0, InvalidUnicodeHexDigitsRepr::Zero)
  }

  /// Bumps the position of all characters by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    self.0.bump(n);
    self
  }

  /// # Panics
  /// - If the length is already 4.
  #[inline(always)]
  pub(crate) fn push_fixed(&mut self, ch: PositionedChar<Char>) {
    self.0.push(ch);
  }
}

impl<Char> AsRef<[PositionedChar<Char>]> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn as_ref(&self) -> &[PositionedChar<Char>] {
    self
  }
}

impl<Char> AsMut<[PositionedChar<Char>]> for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn as_mut(&mut self) -> &mut [PositionedChar<Char>] {
    self
  }
}

impl<Char> core::ops::Deref for InvalidUnicodeHexDigits<Char> {
  type Target = [PositionedChar<Char>];

  #[inline(always)]
  fn deref(&self) -> &Self::Target {
    match &self.0 {
      InvalidUnicodeHexDigitsRepr::Zero => &[],
      InvalidUnicodeHexDigitsRepr::One(a) => core::slice::from_ref(a),
      InvalidUnicodeHexDigitsRepr::Two(ab) => ab,
      InvalidUnicodeHexDigitsRepr::Three(abc) => abc,
      InvalidUnicodeHexDigitsRepr::Four(abcd) => abcd,
    }
  }
}

impl<Char> core::ops::DerefMut for InvalidUnicodeHexDigits<Char> {
  #[inline(always)]
  fn deref_mut(&mut self) -> &mut Self::Target {
    match &mut self.0 {
      InvalidUnicodeHexDigitsRepr::Zero => &mut [],
      InvalidUnicodeHexDigitsRepr::One(a) => core::slice::from_mut(a),
      InvalidUnicodeHexDigitsRepr::Two(ab) => ab,
      InvalidUnicodeHexDigitsRepr::Three(abc) => abc,
      InvalidUnicodeHexDigitsRepr::Four(abcd) => abcd,
    }
  }
}

/// A fixed-width `\u` escape whose digits are not all hex: the ones that are not, the escape's
/// span, and how many characters it took as its digits.
///
/// A bare `\u` takes up to four characters after the `u` as its digits, and stops before a `"`, a
/// `\`, a CR or a LF. In a byte source an ill-formed sequence counts as one character, and a digit
/// is reported by its first byte.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidUnicodeSequence<Char = char> {
  digits: InvalidUnicodeHexDigits<Char>,
  span: Span,
  /// How many characters the escape took as its digits, an ill-formed sequence counting as one.
  taken: u8,
}

impl<Char> InvalidUnicodeSequence<Char> {
  /// Create a new invalid unicode sequence error.
  #[inline(always)]
  pub(crate) const fn fixed(digits: InvalidUnicodeHexDigits<Char>, span: Span, taken: u8) -> Self {
    Self {
      digits,
      span,
      taken,
    }
  }

  /// Returns how many characters the escape took as its digits, an ill-formed sequence counting as
  /// one: at most four, and fewer when a delimiter, a line end or the end of the input cut it
  /// short.
  #[inline(always)]
  pub const fn taken(&self) -> u8 {
    self.taken
  }

  /// Returns `true` if the escape took fewer than the four digits the fixed form needs.
  ///
  /// It counts characters, not bytes, so a digit spelled in more than one byte is one digit.
  #[inline(always)]
  pub const fn is_incomplete(&self) -> bool {
    self.taken < 4
  }

  /// Get the invalid unicode hex digits.
  #[inline(always)]
  pub const fn digits(&self) -> InvalidUnicodeHexDigits<Char>
  where
    Char: Copy,
  {
    self.digits
  }

  /// Get the reference to the invalid unicode hex digits.
  #[inline(always)]
  pub const fn digits_ref(&self) -> &InvalidUnicodeHexDigits<Char> {
    &self.digits
  }

  /// Get the mutable reference to the invalid unicode hex digits.
  #[inline(always)]
  pub const fn digits_mut(&mut self) -> &mut InvalidUnicodeHexDigits<Char> {
    &mut self.digits
  }

  /// Get the span of the invalid unicode sequence.
  #[inline(always)]
  pub const fn span(&self) -> Span {
    self.span
  }

  /// Get the span of the invalid unicode sequence as a reference.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Get the mutable span of the invalid unicode sequence.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Bumps the span of the invalid unicode sequence by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    self.span.bump(&n);
    self.digits_mut().bump(n);
    self
  }
}

/// Why a parsed value is *not* a valid Unicode scalar.
///
/// # Exhaustive, deliberately
///
/// No `#[non_exhaustive]`, unlike every other public enum in this file. A value that is not a
/// Unicode scalar value is a surrogate or lies above `0x10_FFFF`, and the Unicode Standard fixes
/// both ranges, so these two variants are the whole classification rather than smear's vocabulary
/// to grow. [`InvalidUnicodeScalarValue::kind`] hands it out to branch on, and a wildcard arm
/// forced onto that branch could never run.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
pub enum InvalidUnicodeScalarKind {
  /// In the UTF-16 surrogate range: 0xD800..=0xDFFF.
  Surrogate,
  /// Above the Unicode max scalar value: > 0x10_FFFF.
  Overflow,
}

/// An invalid unicode scalar value error.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidUnicodeScalarValue {
  value: u32,
  span: Span,
  kind: InvalidUnicodeScalarKind,
}

impl InvalidUnicodeScalarValue {
  /// Create a new invalid unicode scalar value error.
  #[inline(always)]
  pub(crate) const fn new(value: u32, span: Span, kind: InvalidUnicodeScalarKind) -> Self {
    Self { value, span, kind }
  }

  /// Get the invalid unicode scalar codepoint.
  #[inline(always)]
  pub const fn codepoint(&self) -> u32 {
    self.value
  }

  /// Get the span of the invalid unicode scalar value.
  #[inline(always)]
  pub const fn span(&self) -> Span {
    self.span
  }

  /// Get the span of the invalid unicode scalar value as a reference.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Get the mutable span of the invalid unicode scalar value.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Bumps the span of the invalid unicode scalar value by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    self.span.bump(&n);
    self
  }

  /// Returns the kind of invalid unicode scalar value.
  #[inline(always)]
  pub const fn kind(&self) -> InvalidUnicodeScalarKind {
    self.kind
  }
}

/// More than six hex digits between the braces of a `\u{...}` escape: the payload of
/// [`BracedUnicodeEscapeError::TooManyDigits`].
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TooManyDigits {
  span: Span,
  count: usize,
}

impl TooManyDigits {
  /// Create the refusal of an escape over `span` that holds `count` digits.
  #[inline(always)]
  pub(crate) const fn new(span: Span, count: usize) -> Self {
    Self { span, count }
  }

  /// Get the span of the entire braced unicode escape.
  #[inline(always)]
  pub const fn span(&self) -> Span {
    self.span
  }

  /// Get the span of the entire braced unicode escape as a reference.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Get the mutable span of the entire braced unicode escape.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Get the count of digits found.
  #[inline(always)]
  pub const fn count(&self) -> usize {
    self.count
  }

  /// Bumps the span of the entire braced unicode escape by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    self.span.bump(&n);
    self
  }
}

/// An error encountered during lexing for `\u{...}` (braced) unicode sequences.
#[derive(Debug, Clone, PartialEq, Eq, Hash, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum BracedUnicodeEscapeError {
  /// The opening brace was not closed: `\u{1234`.
  Unclosed(Span),

  /// The braces contained **no** digits: `\u{}`.
  Empty(Span),

  /// More than 6 hex digits inside the braces.
  TooManyDigits(TooManyDigits),

  /// An invalid sequence of unicode in the braces.
  InvalidSequence(Span),

  /// Parsed number is not a Unicode scalar value (surrogate or > 0x10_FFFF).
  InvalidScalar(InvalidUnicodeScalarValue),
}

impl BracedUnicodeEscapeError {
  /// Returns the syntax-error kind this refusal reports as: a value no Unicode scalar has is
  /// [`InvalidUnicodeScalar`](SyntaxErrorKind::InvalidUnicodeScalar), and every malformed spelling
  /// is [`InvalidUnicodeEscape`](SyntaxErrorKind::InvalidUnicodeEscape).
  #[inline]
  pub const fn kind(&self) -> SyntaxErrorKind {
    match self {
      Self::Unclosed(_) | Self::Empty(_) | Self::TooManyDigits(_) | Self::InvalidSequence(_) => {
        SyntaxErrorKind::InvalidUnicodeEscape
      }
      Self::InvalidScalar(_) => SyntaxErrorKind::InvalidUnicodeScalar,
    }
  }

  /// Creates an empty braced unicode escape error.
  #[inline]
  pub const fn empty(span: Span) -> Self {
    Self::Empty(span)
  }

  /// Creates a too many digits in braced unicode escape error.
  #[inline]
  pub const fn too_many_digits(span: Span, count: usize) -> Self {
    Self::TooManyDigits(TooManyDigits::new(span, count))
  }

  /// Creates an unclosed brace in braced unicode escape error.
  #[inline]
  pub const fn unclosed(span: Span) -> Self {
    Self::Unclosed(span)
  }

  /// Creates an overflow error.
  #[inline]
  pub const fn overflow(span: Span, codepoint: u32) -> Self {
    Self::InvalidScalar(InvalidUnicodeScalarValue::new(
      codepoint,
      span,
      InvalidUnicodeScalarKind::Overflow,
    ))
  }

  /// Creates an surrogate error.
  #[inline]
  pub const fn surrogate(span: Span, codepoint: u32) -> Self {
    Self::InvalidScalar(InvalidUnicodeScalarValue::new(
      codepoint,
      span,
      InvalidUnicodeScalarKind::Surrogate,
    ))
  }

  /// Bumps the span of the error by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    match self {
      Self::Unclosed(span) => {
        span.bump(&n);
      }
      Self::Empty(span) => {
        span.bump(&n);
      }
      Self::TooManyDigits(err) => {
        err.bump(n);
      }
      Self::InvalidSequence(span) => {
        span.bump(&n);
      }
      Self::InvalidScalar(err) => {
        err.bump(n);
      }
    }
    self
  }
}

/// An error encountered during lexing for `\uXXXX` (fixed-width) unicode sequences.
#[derive(Debug, Clone, PartialEq, Eq, Hash, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum FixedUnicodeEscapeError<Char = char> {
  /// An incomplete fixed-width unicode escape sequence.
  #[from(skip)]
  Incomplete(Lexeme<Char>),
  /// An invalid fixed-width unicode escape sequence.
  InvalidSequence(InvalidUnicodeSequence<Char>),
  /// An unpaired surrogate in a fixed-width unicode escape sequence.
  UnpairedSurrogate(UnexpectedLexeme<Char, UnpairedSurrogateHint>),
}

impl<Char> FixedUnicodeEscapeError<Char> {
  /// Returns the syntax-error kind this refusal reports as: an unpaired surrogate is
  /// [`InvalidUnicodeScalar`](SyntaxErrorKind::InvalidUnicodeScalar), and a short or non-hex
  /// spelling is [`InvalidUnicodeEscape`](SyntaxErrorKind::InvalidUnicodeEscape).
  #[inline]
  pub const fn kind(&self) -> SyntaxErrorKind {
    match self {
      Self::Incomplete(_) | Self::InvalidSequence(_) => SyntaxErrorKind::InvalidUnicodeEscape,
      Self::UnpairedSurrogate(_) => SyntaxErrorKind::InvalidUnicodeScalar,
    }
  }

  /// Creates a unpaired high surrogate error.
  #[inline]
  pub const fn unpaired_high_surrogate(lexeme: Lexeme<Char>) -> Self {
    Self::UnpairedSurrogate(UnexpectedLexeme::new(lexeme, UnpairedSurrogateHint::High))
  }

  /// Creates a unpaired low surrogate error.
  #[inline]
  pub const fn unpaired_low_surrogate(lexeme: Lexeme<Char>) -> Self {
    Self::UnpairedSurrogate(UnexpectedLexeme::new(lexeme, UnpairedSurrogateHint::Low))
  }

  /// Bumps the span or position of the error by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    match self {
      Self::Incomplete(lexeme) => {
        lexeme.bump(&n);
      }
      Self::InvalidSequence(seq) => {
        seq.bump(n);
      }
      Self::UnpairedSurrogate(lexeme) => {
        lexeme.bump(&n);
      }
    }
    self
  }
}

/// An error encountered during lexing for unicode sequences.
#[derive(Debug, Clone, PartialEq, Eq, Hash, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum UnicodeError<Char = char> {
  /// An error in a fixed-width unicode escape sequence (`\uXXXX`).
  Fixed(FixedUnicodeEscapeError<Char>),
  /// An error in a braced unicode escape sequence (`\u{...}`).
  Braced(BracedUnicodeEscapeError),
}

impl<Char> UnicodeError<Char> {
  /// Returns the syntax-error kind this refusal reports as, which is its escape's.
  #[inline]
  pub const fn kind(&self) -> SyntaxErrorKind {
    match self {
      Self::Fixed(error) => error.kind(),
      Self::Braced(error) => error.kind(),
    }
  }

  /// Creates a unpaired high surrogate error.
  #[inline]
  pub const fn unpaired_high_surrogate(lexeme: Lexeme<Char>) -> Self {
    Self::Fixed(FixedUnicodeEscapeError::unpaired_high_surrogate(lexeme))
  }

  /// Creates a unpaired low surrogate error.
  #[inline]
  pub const fn unpaired_low_surrogate(lexeme: Lexeme<Char>) -> Self {
    Self::Fixed(FixedUnicodeEscapeError::unpaired_low_surrogate(lexeme))
  }

  /// Creates an incomplete fixed-width unicode escape error.
  #[inline]
  pub const fn incomplete_fixed_unicode_escape(lexeme: Lexeme<Char>) -> Self {
    Self::Fixed(FixedUnicodeEscapeError::Incomplete(lexeme))
  }

  /// Creates an invalid fixed-width unicode escape sequence error: `digits` are the ones that are
  /// not hex, and `taken` how many characters the escape took as its digits.
  #[inline]
  pub const fn invalid_fixed_unicode_escape_sequence(
    digits: InvalidUnicodeHexDigits<Char>,
    span: Span,
    taken: u8,
  ) -> Self {
    Self::Fixed(FixedUnicodeEscapeError::InvalidSequence(
      InvalidUnicodeSequence::fixed(digits, span, taken),
    ))
  }

  /// Creates an empty braced unicode escape error.
  #[inline]
  pub const fn empty_braced_unicode_escape(span: Span) -> Self {
    Self::Braced(BracedUnicodeEscapeError::Empty(span))
  }

  /// Creates a too many digits in braced unicode escape error.
  #[inline]
  pub const fn too_many_digits_in_braced_unicode_escape(span: Span, count: usize) -> Self {
    Self::Braced(BracedUnicodeEscapeError::too_many_digits(span, count))
  }

  /// Creates an unclosed brace in braced unicode escape error.
  #[inline]
  pub const fn unclosed_braced_unicode_escape(span: Span) -> Self {
    Self::Braced(BracedUnicodeEscapeError::unclosed(span))
  }

  /// Creates an surrogate in braced unicode escape error.
  #[inline]
  pub const fn surrogate_braced_unicode_escape(span: Span, codepoint: u32) -> Self {
    Self::Braced(BracedUnicodeEscapeError::surrogate(span, codepoint))
  }

  /// Creates an overflow in braced unicode escape error.
  #[inline]
  pub const fn overflow_braced_unicode_escape(span: Span, codepoint: u32) -> Self {
    Self::Braced(BracedUnicodeEscapeError::overflow(span, codepoint))
  }

  /// Creates an invalid braced unicode escape sequence error.
  #[inline]
  pub const fn invalid_braced_unicode_escape_sequence(span: Span) -> Self {
    Self::Braced(BracedUnicodeEscapeError::InvalidSequence(span))
  }

  /// Bumps the span or position of the error by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    match self {
      Self::Fixed(err) => {
        err.bump(n);
      }
      Self::Braced(err) => {
        err.bump(n);
      }
    }
    self
  }
}

/// An escaped character in a GraphQL inline string.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct EscapedCharacter<Char = char> {
  char: PositionedChar<Char>,
  span: Span,
}

impl<Char> EscapedCharacter<Char> {
  /// Create a new escaped character error.
  #[inline(always)]
  pub(crate) const fn new(char: PositionedChar<Char>, span: Span) -> Self {
    Self { char, span }
  }

  /// Get the escaped character.
  #[inline(always)]
  pub const fn char(&self) -> Char
  where
    Char: Copy,
  {
    self.char.char()
  }

  /// Get the reference to the escaped character.
  #[inline(always)]
  pub const fn char_ref(&self) -> &Char {
    self.char.char_ref()
  }

  /// Get the mutable reference to the escaped character.
  #[inline(always)]
  pub const fn char_mut(&mut self) -> &mut Char {
    self.char.char_mut()
  }

  /// Returns the position of the escaped character.
  #[inline(always)]
  pub const fn position(&self) -> usize {
    self.char.position()
  }

  /// Get the span of the escaped character. The span covers the entire escape sequence, e.g. `\d`, `\r`.
  #[inline(always)]
  pub const fn span(&self) -> Span {
    self.span
  }

  /// Get the reference to the span of the escaped character.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Get the mutable reference to the span of the escaped character.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Bumps the span and the position of the character by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    self.span.bump(&n);
    self.char.bump_position(&n);
    self
  }
}

/// An error encountered during lexing for string literals.
#[derive(Debug, Clone, PartialEq, Eq, Hash, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum StringError<Char = char> {
  /// A byte sequence in a string literal that is not well-formed UTF-8.
  ///
  /// Only a byte source (`[u8]`, `Bytes`, `BStr`, `HipByt`, packvec's `Vec<u8, _>`) can hold one,
  /// and its lexer reports each ill-formed sequence in an inline or block literal as one of
  /// these, up to the record's sixteen ([`Omitted`](Self::Omitted) counts the rest). The span is
  /// the sequence's maximal subpart: the bytes up to where they stop being a prefix of any valid
  /// sequence, at least one.
  #[from(skip)]
  UnsupportedCharacter(Lexeme<Char>),
  /// A line terminator inside an inline string literal.
  ///
  /// smear's lexers do not report it: an inline string ends at its first line terminator, before
  /// it, and is [`Unterminated`](Self::Unterminated) there. Only a caller builds one.
  UnexpectedLineTerminator(UnexpectedLexeme<Char, LineTerminatorHint>),
  /// An unexpected escaped character in a string literal.
  UnexpectedEscapedCharacter(EscapedCharacter<Char>),
  /// A backslash that no character follows: the input ends right after it, an inline string's
  /// line does, or (byte sources only) the bytes after it are not well-formed UTF-8.
  ///
  /// The span is the backslash's single byte. Ill-formed bytes after it are reported on their own,
  /// as [`UnsupportedCharacter`](Self::UnsupportedCharacter), when they are no prefix of any
  /// sequence; a truncated prefix is swallowed into the backslash's token and not reported
  /// separately.
  #[from(skip)]
  IncompleteEscape(Span),
  /// A `\x` that two hexadecimal digits do not follow, in the body of a GraphQLx `b"…"` string,
  /// the one body a `\x` escape is read in. Elsewhere `\x` is
  /// [`UnexpectedEscapedCharacter`](Self::UnexpectedEscapedCharacter).
  ///
  /// The span is the `\x` and the hexadecimal digits after it, none or one.
  #[from(skip)]
  InvalidByteEscape(Span),
  /// A unopened string literal. e.g. a string literal that starts with a non-quote character.
  Unopened(UnexpectedLexeme<Option<Char>, LitStrDelimiterHint>),
  /// An unterminated string literal.
  Unterminated(UnexpectedEnd<LitStrDelimiterHint>),
  /// A unicode error in a string literal.
  Unicode(UnicodeError<Char>),
  /// How many more errors the literal held than its record keeps: N more errors in this string
  /// literal were found and not kept.
  ///
  /// The lexers keep a literal's first sixteen errors (`MAX_LEXEME_ERRORS`, a crate constant) in
  /// the order found. Each fault past them is counted and not stored, and when any was, this entry
  /// follows the sixteen. A literal its line or the input ends is closed by
  /// [`Unterminated`](Self::Unterminated) after it, which no count takes, because it says why the
  /// literal's token ends where it does. So a record holds at most eighteen entries, however long
  /// its literal is. It reports [`InvalidSyntax`](SyntaxErrorKind::InvalidSyntax).
  #[from(skip)]
  Omitted(usize),
  /// Any other error in a string literal.
  Other(Cow<'static, str>),
}

impl<Char> Default for StringError<Char> {
  #[inline(always)]
  fn default() -> Self {
    Self::Other(Cow::Borrowed("unknown"))
  }
}

impl<Char> StringError<Char> {
  /// Returns the syntax-error kind this refusal reports as.
  ///
  /// A string literal is refused by its lexer error, which is the diagnostic: this is how that
  /// error's kind is read off the string's own refusal.
  #[inline]
  pub const fn kind(&self) -> SyntaxErrorKind {
    match self {
      Self::UnsupportedCharacter(_) => SyntaxErrorKind::InvalidUtf8,
      Self::UnexpectedLineTerminator(_) => SyntaxErrorKind::LineTerminatorInString,
      Self::UnexpectedEscapedCharacter(_) => SyntaxErrorKind::UnknownEscape,
      Self::IncompleteEscape(_) => SyntaxErrorKind::IncompleteEscape,
      Self::InvalidByteEscape(_) => SyntaxErrorKind::InvalidByteEscape,
      Self::Unopened(_) => SyntaxErrorKind::UnopenedString,
      Self::Unterminated(_) => SyntaxErrorKind::UnterminatedString,
      Self::Unicode(error) => error.kind(),
      Self::Omitted(_) | Self::Other(_) => SyntaxErrorKind::InvalidSyntax,
    }
  }

  /// Creates an unterminated string error.
  #[inline]
  pub const fn unterminated_inline_string() -> Self {
    Self::Unterminated(UnexpectedEnd::with_name(
      0,
      CowStr::from_static("string value"),
      LitStrDelimiterHint::Quote,
    ))
  }

  /// Creates an unterminated block string error.
  #[inline]
  pub const fn unterminated_block_string() -> Self {
    Self::Unterminated(UnexpectedEnd::with_name(
      0,
      CowStr::from_static("string value"),
      LitStrDelimiterHint::TripleQuote,
    ))
  }

  /// Creates an expected open delimiter error.
  #[inline]
  pub const fn unopened_string(ch: Option<Char>, position: usize) -> Self {
    Self::Unopened(UnexpectedLexeme::from_positioned_char(
      PositionedChar::with_position(ch, position),
      LitStrDelimiterHint::QuoteOrTripleQuote,
    ))
  }

  /// Creates an unexpected new line error.
  ///
  /// smear's lexers do not report one; see
  /// [`UnexpectedLineTerminator`](Self::UnexpectedLineTerminator).
  #[inline]
  pub const fn unexpected_new_line(ch: Char, position: usize) -> Self {
    Self::UnexpectedLineTerminator(UnexpectedLexeme::from_positioned_char(
      PositionedChar::with_position(ch, position),
      LineTerminatorHint::NewLine,
    ))
  }

  /// Creates an unexpected carriage return error.
  ///
  /// smear's lexers do not report one; see
  /// [`UnexpectedLineTerminator`](Self::UnexpectedLineTerminator).
  #[inline]
  pub const fn unexpected_carriage_return(ch: Char, position: usize) -> Self {
    Self::UnexpectedLineTerminator(UnexpectedLexeme::from_positioned_char(
      PositionedChar::with_position(ch, position),
      LineTerminatorHint::CarriageReturn,
    ))
  }

  /// Creates an unexpected carriage return + new line error.
  ///
  /// smear's lexers do not report one; see
  /// [`UnexpectedLineTerminator`](Self::UnexpectedLineTerminator).
  #[inline]
  pub const fn unexpected_carriage_return_new_line(span: Span) -> Self {
    Self::UnexpectedLineTerminator(UnexpectedLexeme::from_range_const(
      span,
      LineTerminatorHint::CarriageReturnNewLine,
    ))
  }

  /// Creates an unexpected escaped character error.
  #[inline]
  pub(crate) const fn unexpected_escaped_character(span: Span, ch: Char, position: usize) -> Self {
    Self::UnexpectedEscapedCharacter(EscapedCharacter::new(
      PositionedChar::with_position(ch, position),
      span,
    ))
  }

  /// Bumps the span or position of the error by `n`.
  #[inline]
  pub(crate) fn bump(&mut self, n: usize) -> &mut Self {
    match self {
      Self::Unopened(lexeme) => {
        lexeme.bump(&n);
      }
      Self::UnexpectedLineTerminator(lexeme) => {
        lexeme.bump(&n);
      }
      Self::UnexpectedEscapedCharacter(esc_char) => {
        esc_char.bump(n);
      }
      Self::UnsupportedCharacter(ch) => {
        ch.bump(&n);
      }
      Self::IncompleteEscape(span) | Self::InvalidByteEscape(span) => {
        span.bump(&n);
      }
      Self::Unicode(unicode) => {
        unicode.bump(n);
      }
      Self::Other(_) | Self::Unterminated(_) | Self::Omitted(_) => {}
    };

    self
  }
}

impl<Char> LexemeErrors<StringError<Char>> {
  /// The record of a literal that ends at its closing delimiter: the errors kept, closed by
  /// [`StringError::Omitted`] when more were found.
  #[inline]
  pub(crate) fn into_string_errors(self) -> StringErrors<Char> {
    StringErrors(self.finish(StringError::Omitted))
  }

  /// The record of a literal its line or the input ends: [`into_string_errors`]'s, and after it
  /// `unterminated`. The cap never counts that one away, because it is why the literal's token
  /// ends where it does.
  ///
  /// [`into_string_errors`]: Self::into_string_errors
  #[inline]
  pub(crate) fn into_unterminated(self, unterminated: StringError<Char>) -> StringErrors<Char> {
    let mut errors = self.finish(StringError::Omitted);
    errors.push(unterminated);
    StringErrors(errors)
  }
}

/// A container for storing multiple string errors.
///
/// The record smear's lexers refuse a string literal with holds at most eighteen: the literal's
/// first sixteen errors, [`StringError::Omitted`] counting the rest when there were more, and
/// [`StringError::Unterminated`] when the literal's line or the input ends it.
#[derive(Debug, Default, Clone, PartialEq, Eq, Hash, From, Into, Deref, DerefMut, AsMut, AsRef)]
pub struct StringErrors<Char = char>(std::vec::Vec<StringError<Char>>);

impl<Char> From<StringError<Char>> for StringErrors<Char> {
  #[inline]
  fn from(error: StringError<Char>) -> Self {
    Self(core::iter::once(error).collect())
  }
}

impl<Char> StringErrors<Char> {
  /// Create a new empty errors container with given capacity.
  #[inline]
  pub fn with_capacity(capacity: usize) -> Self {
    Self(std::vec::Vec::with_capacity(capacity))
  }
}

impl<Char> IntoIterator for StringErrors<Char> {
  type Item = StringError<Char>;

  type IntoIter = std::vec::IntoIter<StringError<Char>>;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.0.into_iter()
  }
}

impl<Char> TryFrom<StringErrors<Char>> for StringError<Char> {
  type Error = LengthError;

  #[inline]
  fn try_from(value: StringErrors<Char>) -> Result<Self, Self::Error> {
    match value.len() {
      0 => Err(LengthError::Empty),
      1 => Ok(value.into_iter().next().unwrap()),
      _ => Err(LengthError::TooManyErrors),
    }
  }
}

/// Why a `StringValue` spelling denotes no value — what
/// [`decode_string_value`](crate::decode_string_value),
/// [`decode_string_value_to_string`](crate::decode_string_value_to_string),
/// [`string_value_len`](crate::string_value_len),
/// [`string_value_pieces`](crate::string_value_pieces) and
/// [`string_value_pieces_from_str`](crate::string_value_pieces_from_str) refuse — or why
/// `decode_string_value` or a piece walk stopped handing it out.
///
/// None of the three refusals of a spelling is reachable from a spelling the parsers lexed. A
/// missing delimiter and a bad escape are what the lexer itself refuses, and so is content that is
/// not UTF-8: a text source cannot hold it, and the byte lexer refuses such a string literal
/// (smear#246). A decoder that reads a spelling rather than trusting where it came from answers
/// them instead of guessing. [`Sink`](Self::Sink) is not about the spelling at all: it is the
/// caller's writer refusing a write, or the caller's callback refusing a piece.
#[derive(
  Debug, Clone, Copy, PartialEq, Eq, Hash, thiserror::Error, IsVariant, TryUnwrap, Unwrap,
)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum StringValueError {
  /// The spelling is not wrapped in `"…"` or `"""…"""`.
  #[error("a string value is not wrapped in `\"` or `\"\"\"`")]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Unquoted,
  /// The value is not UTF-8, which draft §2.9's `StringValue` — a sequence of Unicode scalar values
  /// — always is.
  #[error("a string value is not UTF-8")]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  NotUtf8,
  /// The backslash at this byte offset of the spelling begins no escape draft §2.9.1 defines: an
  /// unknown character after it, too few or too many hex digits, or a code point that is a lone
  /// surrogate or past U+10FFFF.
  #[error("the backslash at byte {0} begins no string escape")]
  InvalidEscape(usize),
  /// The writer [`decode_string_value`](crate::decode_string_value) was handed refused a write. It
  /// holds a prefix of the value, and nothing was written to it after the refusal.
  ///
  /// Or the callback [`string_value_pieces`](crate::string_value_pieces) or
  /// [`string_value_pieces_from_str`](crate::string_value_pieces_from_str) was handed refused a
  /// piece, the last one it was handed: the walk stopped there.
  ///
  /// [`core::fmt::Error`] carries nothing, so neither does this: a `fmt::Write` implementation
  /// reports only *that* it failed, and inventing a cause here would be a claim the writer never
  /// made.
  #[error("the writer refused a write")]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Sink,
}
