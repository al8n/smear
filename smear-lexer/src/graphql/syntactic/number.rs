//! The grammar of GraphQL's numbers, which reads what the quick scan does not take.
//!
//! It knows an `Int`, a `Float`, and a `+` or a `-` alone, which are refused. Its two instances, over
//! a `str` and over a `[u8]`, run the lossless lexer's own number handlers
//! (`graphql/handlers/{str,slice}.rs`), so both lexers refuse a number with the same error. A variant
//! has no text: [`read_number`](NumberUnit::read_number) says what a number is and where it ends, and
//! the lexer cuts its text out of the source.

use tokora::{SimpleSpan, state::RecursionLimitExceeded};

use crate::{
  graphql::{error::LexerErrors, syntactic::SyntacticTokenKind},
  text::Unit,
};

/// What a number is. One that is refused is an error, and none of these.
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
          syntactic::number::{NumberToken, NumberUnit},
        },
        text::Unit,
      };

      type TokenErrors = LexerErrors<$char, RecursionLimitExceeded>;

      #[derive(Logos, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
      #[logos(
        crate = tokora::logos,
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

      impl From<Token> for NumberToken {
        #[inline(always)]
        fn from(value: Token) -> Self {
          match value {
            Token::Float => Self::Float,
            Token::Int => Self::Int,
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
            Ok(token) => Ok((token.into(), span.end)),
            Err(errors) => Err((errors, span.into())),
          }
        }
      }
    }
  };
}

number_token_impl!(str_number(char, str, true));
number_token_impl!(slice_number(u8, slice, false));
