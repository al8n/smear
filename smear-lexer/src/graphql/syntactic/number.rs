//! Focused GraphQL number sub-lexer.
//!
//! [`NumberToken`] is the classification returned by this number sub-lexer.
//! Its two primitive Logos grammars recognize ONLY numeric literals (`Int` /
//! `Float`) plus the bare `+`/`-` error tokens — the exact slow paths the SIMD
//! lexer's `scan_number` fast path refuses. They call the **same frozen number
//! handlers** (`graphql/handlers/{str,slice}.rs`), so every number error is
//! byte-identical to the pre-SIMD lexer's without re-deriving any diagnostic.
//!
//! The SIMD lexer delegates a malformed number to this grammar via
//! `SyntacticLexer::delegate_number_to_logos` (instantiating
//! `simd::delegate_to_logos::<NumberLexerToken<Char>>`) and maps the returned
//! classification with a slice from the original outer source. The adapter's
//! `Error` is the SAME `LexerErrors<Char, RecursionLimitExceeded>`
//! `SyntacticToken` uses, so the `Delegated::Error` arm needs zero conversion.
//!
//! The inner `Token` enums are unit-variant Logos grammars. Their `utf8`
//! setting selects a primitive `str` or `[u8]` source. Their callbacks retain
//! the frozen handlers but discard matched slices; `NumberLexerToken<Char>`
//! only adapts the classification to tokora's trait types, avoiding any
//! source-wrapper conversion.

use tokora::{SimpleSpan, state::RecursionLimitExceeded};

use crate::{
  graphql::{error::LexerErrors, syntactic::SyntacticTokenKind},
  text::Unit,
};

use super::SyntacticToken;

/// A classification-only focused numeric token. It only ever identifies a valid
/// `Int`/`Float`; every numeric anomaly is reported as an error by the reused
/// handlers, never as a variant here.
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub(crate) enum NumberToken {
  /// Float literal token.
  Float,
  /// Int literal token.
  Int,
}

impl NumberToken {
  /// Returns the kind of the token.
  #[inline]
  pub(crate) const fn kind(&self) -> SyntacticTokenKind {
    match self {
      Self::Int => SyntacticTokenKind::Int,
      Self::Float => SyntacticTokenKind::Float,
    }
  }

  /// Combines this delegated classification with its zero-copy outer-source slice.
  #[inline(always)]
  pub(crate) fn into_syntactic_token<Slice>(self, slice: Slice) -> SyntacticToken<Slice> {
    match self {
      Self::Int => SyntacticToken::LitInt(slice),
      Self::Float => SyntacticToken::LitFloat(slice),
    }
  }
}

/// Tokora adapter for the primitive Logos number grammars.
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub(crate) struct NumberLexerToken<Char> {
  number: NumberToken,
  _char: core::marker::PhantomData<fn() -> Char>,
}

impl<Char> NumberLexerToken<Char> {
  #[inline(always)]
  const fn new(number: NumberToken) -> Self {
    Self {
      number,
      _char: core::marker::PhantomData,
    }
  }

  #[inline(always)]
  pub(crate) const fn into_number_token(self) -> NumberToken {
    self.number
  }
}

/// A unit of text that the number grammar is written for: `char` over a text, `u8` over its bytes.
pub(crate) trait NumberUnit: Unit {
  /// Reads the number at `at` of `text`: what it is and where it ends, or its refusal and the span
  /// of that.
  ///
  /// It is for what the quick scan did not take, so a refusal is what it gives nearly always.
  fn read_number(
    text: &Self::Text,
    at: usize,
  ) -> Result<(NumberToken, usize), (LexerErrors<Self, RecursionLimitExceeded>, SimpleSpan)>;
}

/// Internal implementation macro for one primitive Logos number grammar.
macro_rules! number_token_impl {
  // One primitive `str` or `[u8]` Logos grammar.
  ($mod:ident ($char:ty, $handlers:ident, $utf8:tt)) => {
    mod $mod {
      use tokora::{
        SimpleSpan,
        logos::Logos,
        state::RecursionLimitExceeded,
      };
      use crate::{
        graphql::{
          error::{DecimalError, FloatError, LexerErrors},
          handlers,
          syntactic::{
            SyntacticTokenKind,
            number::{NumberLexerToken, NumberToken, NumberUnit},
          },
        },
        text::Unit,
      };

      type TokenErrors = LexerErrors<$char, RecursionLimitExceeded>;

      #[derive(Logos, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
      #[logos(
        crate = tokora::logos,
        extras = crate::limits::SyntacticLimits,
        skip r"[ \t,\r\n\u{FEFF}]+|#[^\n\r]*?",
        utf8 = $utf8,
        error(TokenErrors, handlers::$handlers::default_error)
      )]
      #[logos(subpattern digit = r"[0-9]")]
      #[logos(subpattern non_zero_digit = r"[1-9]")]
      #[logos(subpattern int = r"-?(0|(?&non_zero_digit)(?&digit)*)")]
      #[logos(subpattern esign = r"[eE][+-]?")]
      #[logos(subpattern exp = r"(?&esign)(?&digit)+")]
      #[logos(subpattern frac = r"\.(?&digit)+")]
      pub enum Token {
        #[regex("-?0(?&digit)+((?&frac)(?&exp)|(?&frac)|(?&exp))", |lexer| handlers::$handlers::handle_leading_zero_and_number_suffix_error(lexer, FloatError::LeadingZeros, FloatError::UnexpectedSuffix).map(|_| ()))]
        #[regex("(?&int)((?&frac)(?&exp)|(?&frac)|(?&exp))", |lexer| handlers::$handlers::handle_decimal_suffix(lexer, FloatError::UnexpectedSuffix).map(|_| ()))]
        #[regex(
          "-?(?&frac)(?&exp)?",
          |lexer| handlers::$handlers::handle_float_missing_integer_part_error_then_check_suffix(lexer).map(|_| ())
        )]
        #[regex("-?0(?&digit)+(?&frac)(?&esign)", |lexer| handlers::$handlers::handle_leading_zeros_and_exponent_error(lexer).map(|_| ()))]
        #[regex("-?(0|(?&non_zero_digit)(?&digit)*)(?&frac)(?&esign)", |lexer| handlers::$handlers::handle_exponent_error(lexer).map(|_| ()))]
        #[regex("-?0(?&digit)+\\.", |lexer| handlers::$handlers::handle_leading_zeros_and_fractional_error(lexer).map(|_| ()))]
        #[regex("-?(0|(?&non_zero_digit)(?&digit)*)\\.", |lexer| handlers::$handlers::handle_fractional_error(lexer).map(|_| ()))]
        #[regex("-?0(?&digit)+(?&esign)", |lexer| handlers::$handlers::handle_leading_zeros_and_exponent_error(lexer).map(|_| ()))]
        #[regex("-?(0|(?&non_zero_digit)(?&digit)*)(?&esign)", |lexer| handlers::$handlers::handle_exponent_error(lexer).map(|_| ()))]
        Float,

        #[regex("(?&int)", |lexer| handlers::$handlers::handle_decimal_suffix(lexer, DecimalError::UnexpectedSuffix).map(|_| ()))]
        #[regex("-?0(?&digit)+", |lexer| handlers::$handlers::handle_leading_zero_and_number_suffix_error(lexer, DecimalError::LeadingZeros, DecimalError::UnexpectedSuffix).map(|_| ()))]
        #[token("-", |lexer| handlers::$handlers::unexpected_minus_token(lexer).map(|_| ()))]
        #[token("+", |lexer| handlers::$handlers::unexpected_plus_token(lexer).map(|_| ()))]
        Int,
      }

      impl From<Token> for NumberLexerToken<$char> {
        #[inline(always)]
        fn from(value: Token) -> Self {
          match value {
            Token::Float => Self::new(NumberToken::Float),
            Token::Int => Self::new(NumberToken::Int),
          }
        }
      }

      impl NumberUnit for $char {
        #[cold]
        #[inline(never)]
        fn read_number(
          text: &<$char as Unit>::Text,
          at: usize,
        ) -> Result<(NumberToken, usize), (TokenErrors, SimpleSpan)> {
          let mut lexer = Token::lexer(text);
          lexer.bump(at);
          let read = lexer.next().expect("a source does not end where a number begins");
          let span = lexer.span();
          match read {
            Ok(token) => Ok((NumberLexerToken::from(token).into_number_token(), span.end)),
            Err(errors) => Err((errors, span.into())),
          }
        }
      }

      impl tokora::Token<'_> for NumberLexerToken<$char> {
        type Kind = SyntacticTokenKind;
        type Error = TokenErrors;

        /// `Unbounded`, because `WithinSpan` is FALSIFIED for this vocabulary.
        ///
        /// The claim would be about the generated DFA, not about the callbacks, and `logos`
        /// backtracks to the last accepting prefix after probing past it. This grammar has a gap
        /// that backtrack falls into: over `-.5` truncated at `k = 2`, `-` is an accepting rule of
        /// its own, `-.` is accepted by nothing, and `-.5` is one float — so the prefix `-.`
        /// commits an item at `0..1` the complete parse does not have.
        /// `tokora::conformance::Harness::run_partial` reports it as `split k=2: a non-final
        /// prefix drain yielded 1 items but the complete parse has only 0 ending strictly before
        /// the cut`, in both dialects and at both doors.
        ///
        /// The exact frontier is not reachable either: a `logos` callback runs only at the leaf
        /// the DFA accepted, and that leaf is `-`, whose rule carries none — so `State::take_probe`
        /// has nothing to record. The price of `Unbounded` is paid by a `Partial` consumer alone,
        /// which buffers until the stream is sealed; every door this workspace ships is
        /// `Complete`, where there is no holdback at all.
        const SCAN_LOOKAHEAD: tokora::ScanLookahead = tokora::ScanLookahead::Unbounded;

        #[inline(always)]
        fn kind(&self) -> Self::Kind {
          self.number.kind()
        }

        #[inline(always)]
        fn is_trivia(&self) -> bool {
          false
        }
      }

      impl tokora::lexer::FromLogos<'_> for NumberLexerToken<$char> {
        type Logos = Token;

        #[inline(always)]
        fn from_logos(logos_token: Self::Logos) -> Self {
          Self::from(logos_token)
        }
      }
    }
  };
}

number_token_impl!(str_number(char, str, true));
number_token_impl!(slice_number(u8, slice, false));
