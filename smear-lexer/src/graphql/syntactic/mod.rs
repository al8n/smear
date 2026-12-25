use core::{fmt, marker::PhantomData};

use derive_more::{IsVariant, TryUnwrap, Unwrap};

use tokora::{Slice, punct::*, state::RecursionLimitExceeded, token::*, utils::DowncastRef};

use super::{
  super::{LitBlockStr, LitInlineStr},
  ContextualKeyword, error,
};

// The nesting ceiling and the budget that carries it, surfaced beside the lexer they govern.
// This position used to hold `DEFAULT_RECURSION_LIMIT = 500`, a constant that only restated
// tokora's inherited default and named no decision; smear issue #61 replaced it with one that is
// derived, and with the type whose `Default` actually delivers it.
pub use crate::limits::{MAX_NESTING_DEPTH, SyntacticLimits};

/// The grammar of all numbers, which reads what the quick scan does not take.
pub(crate) mod number;

mod scan;

#[cfg(test)]
mod tests;

/// Check if a `SyntacticToken` is a GraphQL keyword, returning the keyword string if so.
#[inline]
pub fn graphql_keyword<S>(tok: &SyntacticToken<S>) -> Option<&'static str>
where
  SyntacticToken<S>: DowncastRef<ContextualKeyword>,
{
  tok.downcast_ref().map(ContextualKeyword::as_str)
}

/// The error data type for lexing based on syntactic token with `char` source.
pub type SyntacticLexerErrorData<Char = char> = error::LexerErrorData<Char, RecursionLimitExceeded>;
/// The error type for lexing based on syntactic token with `char` source.
pub type SyntacticLexerError<Char = char> = error::LexerError<Char, RecursionLimitExceeded>;
/// A collection of errors for syntactic token with `char` source.
pub type SyntacticLexerErrors<Char = char> = error::LexerErrors<Char, RecursionLimitExceeded>;

/// A syntactic token for GraphQL lexing that only includes syntactically significant tokens.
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
/// - **Commas**: `,`
/// - **Byte Order Mark (BOM)**: `\u{FEFF}`
///
/// These trivia tokens are defined by the lexer's skip pattern and are discarded during tokenization.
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
/// | Commas | ❌ Skipped | ✅ Preserved |
/// | Performance | ⚡ Fast | 🐢 Slower |
/// | Use case | Servers, execution | Formatters, linters, IDEs |
///
/// # Example
///
/// ```
/// use smear_lexer::{
///   Tokens,
///   graphql::syntactic::{SyntacticLexer, SyntacticToken},
/// };
///
/// // The blanks are no tokens.
/// let tokens: Vec<_> = Tokens::<SyntacticLexer>::new("{ user }")
///   .map(|item| item.data.expect_token("the text is lexed"))
///   .collect();
/// assert_eq!(
///   tokens,
///   [SyntacticToken::LBrace, SyntacticToken::Identifier("user"), SyntacticToken::RBrace],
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
  /// Ampersand `&` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Ampersand,
  /// At `@` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  At,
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
  /// Colon `:` token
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
  /// Spread operator `...` token
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Spread,
  /// Identifier token
  Identifier(S),
  /// Float literal token
  LitFloat(S),
  /// Int literal token
  LitInt(S),
  /// Inline string token
  LitInlineStr(LitInlineStr<S>),
  /// Block string token
  LitBlockStr(LitBlockStr<S>),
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

impl<'a, S> tokora::Token<'a> for SyntacticToken<S>
where
  S: Slice<'a> + Clone + 'a,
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

impl<'a, S> KeywordToken<'a> for SyntacticToken<S>
where
  S: Slice<'a> + Clone + 'a,
  SyntacticToken<S>: DowncastRef<ContextualKeyword>,
{
  fn keyword(&self) -> Option<&'static str> {
    self.downcast_ref().map(ContextualKeyword::as_str)
  }
}

impl<'a, S> IdentifierToken<'a> for SyntacticToken<S>
where
  S: Slice<'a> + Clone + 'a,
{
  #[inline(always)]
  fn is_identifier(&self) -> bool {
    matches!(self, Self::Identifier(_))
  }
}

impl<'a, S> LitToken<'a> for SyntacticToken<S>
where
  S: Slice<'a> + Clone + 'a,
  SyntacticToken<S>: DowncastRef<ContextualKeyword>,
{
  #[inline(always)]
  fn is_decimal_literal(&self) -> bool {
    matches!(self, Self::LitInt(_))
  }

  #[inline(always)]
  fn is_float_literal(&self) -> bool {
    matches!(self, Self::LitFloat(_))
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

impl<'a, S> PunctuatorToken<'a> for SyntacticToken<S>
where
  S: Slice<'a> + Clone + 'a,
{
  #[inline(always)]
  fn pipe() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Pipe)
  }

  #[inline(always)]
  fn ampersand() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Ampersand)
  }

  #[inline(always)]
  fn at() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::At)
  }

  #[inline(always)]
  fn colon() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Colon)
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
  fn open_brace() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::LBrace)
  }

  #[inline(always)]
  fn close_brace() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::RBrace)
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
  fn equal() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Equal)
  }

  #[inline(always)]
  fn exclamation() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Bang)
  }

  #[inline(always)]
  fn dollar() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Dollar)
  }

  #[inline(always)]
  fn spread() -> Option<Self::Kind> {
    Some(SyntacticTokenKind::Spread)
  }
}

impl<S> SyntacticToken<S> {
  /// Returns `true` if the token is a GraphQL enum value, which is defined as an identifier that is not a reserved keyword.
  pub fn is_enum_value_literal(&self) -> bool
  where
    SyntacticToken<S>: DowncastRef<ContextualKeyword>,
  {
    matches!(self, Self::Identifier(_))
      && !matches!(
        self.downcast_ref(),
        Some(ContextualKeyword::True | ContextualKeyword::False | ContextualKeyword::Null)
      )
  }
}

macro_rules! into_token_kind {
  ($($ty:ident::$kind:ident),* $(,)?) => {
    $(
      impl<S, C, L> From<$ty<S, C, L>> for SyntacticTokenKind
      where
        L: ?Sized,
      {
        #[inline(always)]
        fn from(_: $ty<S, C, L>) -> Self {
          Self::$kind
        }
      }
    )*
  };
}

into_token_kind!(
  Pipe::Pipe,
  Ampersand::Ampersand,
  At::At,
  Colon::Colon,
  OpenParen::LParen,
  CloseParen::RParen,
  OpenBrace::LBrace,
  CloseBrace::RBrace,
  OpenBracket::LBracket,
  CloseBracket::RBracket,
  Equal::Equal,
  Exclamation::Bang,
  Dollar::Dollar,
  Spread::Spread
);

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
  /// At `@` token
  At,
  /// Left bracket `[` token
  LBracket,
  /// Right bracket `]` token
  RBracket,
  /// Left brace `{` token
  LBrace,
  /// Right brace `}` token
  RBrace,
  /// Pipe `|` token
  Pipe,
  /// Bang `!` token
  Bang,
  /// Ampersand `&` token
  Ampersand,
}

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
      Self::LParen => f.write_str("`(`"),
      Self::RParen => f.write_str("`)`"),
      Self::Spread => f.write_str("`...`"),
      Self::Colon => f.write_str("`:`"),
      Self::Equal => f.write_str("`=`"),
      Self::At => f.write_str("`@`"),
      Self::LBracket => f.write_str("`[`"),
      Self::RBracket => f.write_str("`]`"),
      Self::LBrace => f.write_str("`{`"),
      Self::RBrace => f.write_str("`}`"),
      Self::Pipe => f.write_str("`|`"),
      Self::Bang => f.write_str("`!`"),
      Self::Ampersand => f.write_str("`&`"),
    }
  }
}

/// The lexer of GraphQL's significant tokens over a source `S`: a `str`, a `[u8]`, or one of the
/// backings that the crate's features add.
///
/// It is a name, and has no value. What it does is one function from a source, a place and a
/// [state](SyntacticLimits) to an item, which a parser's input calls. [`Tokens`](crate::Tokens)
/// lexes a whole source with it:
///
/// ```
/// use smear_lexer::{Tokens, graphql::syntactic::SyntacticLexer};
///
/// let mut tokens = Tokens::<SyntacticLexer>::new("{ user(id: 4) } # one user");
/// let item = tokens.nth(1).expect("there are eight");
/// assert_eq!(tokens.text(&item.span), "user");
/// assert_eq!(tokens.count(), 6);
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

#[cfg(test)]
mod str_arm_tests;

#[cfg(test)]
mod num_arm_tests;

#[cfg(test)]
mod generic_source_tests;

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
