//! The grammar of GraphQLx's numbers, which reads what the quick scan does not take, and the sign's
//! grammar, with which the lossless lexer reads a `-`.
//!
//! The first knows an integer in each of its four bases, a decimal and a hexadecimal float, and a
//! `-` alone, which is an operator. A `-` that touches a digit or a fraction is the sign of a
//! number: the longest match tells the two apart. Its two instances, over a `str` and over a `[u8]`,
//! run the lossless lexer's own number handlers (`graphqlx/handlers/{str,slice}.rs`), so both lexers
//! refuse a number with the same error. A variant has no text:
//! [`read_number`](NumberUnit::read_number) says what a number is and where it ends, and the lexer
//! cuts its text out of the source.
//!
//! `number_token_impl!` writes these rules once and renders them a second way:
//! the `sign` grammars, over the same two alphabets, where each rule answers its
//! own tag and runs no handler, no hook and no state. The lossless grammar
//! matches a `-` alone and reads the lexeme from it with one of them, and its
//! callback then runs the matched rule's hook and handler on the lossless lexer.
//! So the lossless grammar's longest match at a `-`, its charge and its errors
//! are the ones these rules make.

use tokora::{SimpleSpan, state::RecursionLimitExceeded};

use crate::{
  graphqlx::{
    LitFloat, LitInt,
    error::LexerErrors,
    syntactic::{SyntacticToken, SyntacticTokenKind},
  },
  text::Unit,
};

/// The state of the number grammar: is the number inside a `const { … }` block? There an incomplete
/// number's refusal ends before a brace or an angle bracket, as the lossless grammar's does.
///
/// `pub` because the grammar's Logos token, which is `pub`, names it as its `Extras`. This module
/// is crate-private and nothing re-exports the type, so no caller can name it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct NumberState {
  in_block: bool,
}

impl NumberState {
  /// Whether the number is inside a `const { … }` block.
  #[inline(always)]
  pub(crate) const fn in_block(&self) -> bool {
    self.in_block
  }
}

/// What a number is, or a `-` alone. One that is refused is an error, and none of these.
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub(crate) enum NumberToken {
  /// Decimal float literal token.
  Float,
  /// Hexadecimal float literal token.
  HexFloat,
  /// Decimal integer literal token.
  Decimal,
  /// Binary integer literal token.
  Binary,
  /// Octal integer literal token.
  Octal,
  /// Hexadecimal integer literal token.
  Hex,
  /// Bare `-` operator (valid whenever a non-digit follows).
  Minus,
}

impl NumberToken {
  /// Returns the kind of the token.
  #[inline]
  pub(crate) const fn kind(&self) -> SyntacticTokenKind {
    match self {
      Self::Decimal | Self::Hex | Self::Binary | Self::Octal => SyntacticTokenKind::Int,
      Self::Float | Self::HexFloat => SyntacticTokenKind::Float,
      Self::Minus => SyntacticTokenKind::Minus,
    }
  }

  /// The token of the text that was read.
  #[inline(always)]
  pub(crate) fn into_syntactic_token<Slice>(self, slice: Slice) -> SyntacticToken<Slice> {
    match self {
      Self::Float => SyntacticToken::LitFloat(LitFloat::Decimal(slice)),
      Self::HexFloat => SyntacticToken::LitFloat(LitFloat::Hex(slice)),
      Self::Decimal => SyntacticToken::LitInt(LitInt::Decimal(slice)),
      Self::Binary => SyntacticToken::LitInt(LitInt::Binary(slice)),
      Self::Octal => SyntacticToken::LitInt(LitInt::Octal(slice)),
      Self::Hex => SyntacticToken::LitInt(LitInt::Hex(slice)),
      Self::Minus => {
        let _ = slice;
        SyntacticToken::Minus
      }
    }
  }
}

/// A unit of text that the number grammar is written for: `char` over a text, `u8` over its bytes.
pub(crate) trait NumberUnit: Unit {
  /// Reads the number, or the bare `-`, at `at` of `text`: what it is and where it ends, or its
  /// refusal and the span of that. `in_block` says that it is inside a `const { … }` block, where a
  /// refusal ends before a brace or an angle bracket.
  fn read_number(
    text: &Self::Text,
    at: usize,
    in_block: bool,
  ) -> Result<(NumberToken, usize), (LexerErrors<Self, RecursionLimitExceeded>, SimpleSpan)>;
}

/// The number grammars' one macro: the subpatterns and every rule a number or a `-` can
/// be, written once, and three ways to render them.
///
/// - `number_token_impl!(name(Char, handlers, utf8))` is one syntactic instance: a primitive `str`
///   or `[u8]` grammar whose rules run the number handlers, for the syntactic lexer.
/// - `number_token_impl!(sign name(utf8))` is one instance of the sign's grammar: the same rules
///   over the same alphabets, each answering its tag and running nothing, for the lossless
///   grammar's `-` rule.
/// - `number_token_impl!(rules)` is `sign::Rule`, one tag for each rule.
macro_rules! number_token_impl {
  ($mod:ident ($char:ty, $handlers:ident, $utf8:tt)) => {
    number_token_impl! { @rules [syntactic $mod ($char, $handlers, $utf8)] }
  };
  (sign $mod:ident ($utf8:tt)) => {
    number_token_impl! { @rules [sign $mod ($utf8)] }
  };
  (rules) => {
    number_token_impl! { @rules [rules] }
  };
  // Each rule: the variant of the syntactic grammar it belongs to, its kind and pattern, its tag
  // and, for every rule but the bare `-`, the number handler a syntactic instance runs, with the
  // arguments that follow the lexer.
  (@rules [$($instance:tt)*]) => {
    number_token_impl! {
      @emit $($instance)*
      [
        digit = "[0-9]",
        hex_digit = "[0-9a-fA-F]",
        octal_digit = "[0-7]",
        binary_digit = "[01]",
        digits_with_sep = "[0-9_]*[0-9][0-9_]*",
        hex_digits_with_sep = "[0-9a-fA-F_]*[0-9a-fA-F][0-9a-fA-F_]*",
        decimal = "-?(?&digit)[0-9_]*",
        hex_start = "-?0x_*",
        hex = "(?&hex_start)(?&hex_digit)[0-9a-fA-F_]*",
        octal_start = "-?0o_*",
        octal = "(?&octal_start)(?&octal_digit)[0-7_]*",
        binary_start = "-?0b_*",
        binary = "(?&binary_start)(?&binary_digit)[01_]*",
        frac = "\\.(?&digits_with_sep)",
        esign = "[eE][+-]?",
        exp = "(?&esign)(?&digits_with_sep)",
        psign = "[pP][+-]?",
        hex_exp = "(?&psign)(?&digits_with_sep)",
        hex_frac = "\\.(?&hex_digits_with_sep)",
        int_suffix = "_?[iu](0|[1-9][0-9]*)",
        float_suffix = "_?f(32|64)",
      ]
      {
        Minus {
          token "-" => Minus,
        },
        Float {
          regex "(?&decimal)((?&frac)(?&exp)|(?&frac)|(?&exp))"
            => Float(handle_decimal_suffix[FloatError::UnexpectedSuffix]),
          regex "-?(?&frac)(?&exp)?"
            => FloatMissingInteger(handle_float_missing_integer_part_error_then_check_suffix[]),
          regex "(?&decimal)(?&frac)(?&esign)"
            => FloatFractionEmptyExponent(handle_exponent_error[]),
          regex "(?&decimal)\\._*" => FloatEmptyFraction(handle_fractional_error[]),
          regex "(?&decimal)(?&esign)" => FloatEmptyExponent(handle_exponent_error[]),
          regex "(?&decimal)((?&frac)(?&exp)|(?&frac)|(?&exp))(?&float_suffix)"
            => FloatSuffixed(handle_float_suffix[FloatError::UnexpectedSuffix]),
          regex "(?&decimal)(?&float_suffix)"
            => IntegerFloatSuffixed(handle_float_suffix[DecimalError::UnexpectedSuffix]),
        },
        HexFloat {
          regex "(?&hex)(?&hex_frac)?(?&hex_exp)"
            => HexFloat(handle_valid_hex_float_suffix[HexFloatError::UnexpectedSuffix]),
          regex "(?&hex)(?&hex_frac)"
            => HexFloatMissingExponent(handle_hex_float_missing_exponent_then_check_suffix[]),
          regex "-?(?&hex_frac)(?&hex_exp)"
            => HexFloatMissingInteger(
              handle_hex_float_missing_integer_part_error_then_check_suffix[]
            ),
          regex "(?&hex)(?&hex_frac)(?&psign)"
            => HexFloatFractionEmptyExponent(handle_hex_exponent_error[]),
          regex "(?&hex)\\._*" => HexFloatEmptyFraction(handle_hex_fractional_error[]),
          regex "(?&hex)(?&psign)" => HexFloatEmptyExponent(handle_hex_exponent_error[]),
          regex "(?&hex)(?&hex_frac)?(?&hex_exp)(?&float_suffix)"
            => HexFloatSuffixed(handle_float_suffix[HexFloatError::UnexpectedSuffix]),
        },
        Decimal {
          regex "(?&decimal)" => Decimal(handle_decimal_suffix[DecimalError::UnexpectedSuffix]),
          regex "(?&decimal)(?&int_suffix)"
            => DecimalSuffixed(handle_int_suffix[DecimalError::UnexpectedSuffix]),
        },
        Binary {
          regex "(?&binary)" => Binary(handle_valid_binary_suffix[BinaryError::UnexpectedSuffix]),
          regex "(?&binary_start)" => BinaryMissingDigits(handle_invalid_binary_suffix[]),
          regex "(?&binary)(?&int_suffix)"
            => BinarySuffixed(handle_int_suffix[BinaryError::UnexpectedSuffix]),
        },
        Octal {
          regex "(?&octal)" => Octal(handle_valid_octal_suffix[OctalError::UnexpectedSuffix]),
          regex "(?&octal_start)" => OctalMissingDigits(handle_invalid_octal_suffix[]),
          regex "(?&octal)(?&int_suffix)"
            => OctalSuffixed(handle_int_suffix[OctalError::UnexpectedSuffix]),
        },
        Hex {
          regex "(?&hex)" => Hex(handle_valid_hex_suffix[HexError::UnexpectedSuffix]),
          regex "(?&hex_start)" => HexMissingDigits(handle_invalid_hex_suffix[]),
          regex "(?&hex)(?&int_suffix)" => HexSuffixed(handle_int_suffix[HexError::UnexpectedSuffix]),
        },
      }
    }
  };
  (@emit syntactic $mod:ident ($char:ty, $handlers:ident, $utf8:tt)
    [$($sub:ident = $sub_pattern:literal),* $(,)?]
    {$(
      $variant:ident {$(
        $kind:ident $pattern:literal => $tag:ident $(($handler:ident [$($arg:tt)*]))?
      ),* $(,)?}
    ),* $(,)?}
  ) => {
    mod $mod {
      use tokora::{
        SimpleSpan,
        logos::Logos,
        state::RecursionLimitExceeded,
      };
      use crate::{
        graphqlx::{
          error::{
            BinaryError, DecimalError, FloatError, HexError, HexFloatError, LexerErrors, OctalError,
          },
          handlers,
          syntactic::number::{NumberState, NumberToken, NumberUnit},
        },
        text::Unit,
      };

      type TokenErrors = LexerErrors<$char, RecursionLimitExceeded>;

      #[derive(Logos, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
      #[logos(
        crate = tokora::logos,
        extras = crate::graphqlx::syntactic::number::NumberState,
        skip r"[ \t,\r\n\u{FEFF}]+|#[^\n\r]*?",
        utf8 = $utf8,
        error(TokenErrors, handlers::$handlers::default_error)
      )]
      $(#[logos(subpattern $sub = $sub_pattern)])*
      pub enum Token {
        $(
          $(
            #[$kind($pattern $(, |lexer| handlers::$handlers::$handler(lexer, $($arg)*).map(|_| ()))?)]
          )*
          $variant,
        )*
      }

      impl From<Token> for NumberToken {
        #[inline(always)]
        fn from(value: Token) -> Self {
          match value {
            Token::Float => Self::Float,
            Token::HexFloat => Self::HexFloat,
            Token::Decimal => Self::Decimal,
            Token::Binary => Self::Binary,
            Token::Octal => Self::Octal,
            Token::Hex => Self::Hex,
            Token::Minus => Self::Minus,
          }
        }
      }

      impl NumberUnit for $char {
        #[inline(never)]
        fn read_number(
          text: &<$char as Unit>::Text,
          at: usize,
          in_block: bool,
        ) -> Result<(NumberToken, usize), (TokenErrors, SimpleSpan)> {
          let mut lexer = Token::lexer_with_extras(text, NumberState { in_block });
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
  (@emit sign $mod:ident ($utf8:tt)
    [$($sub:ident = $sub_pattern:literal),* $(,)?]
    {$(
      $variant:ident {$(
        $kind:ident $pattern:literal => $tag:ident $(($handler:ident [$($arg:tt)*]))?
      ),* $(,)?}
    ),* $(,)?}
  ) => {
    /// The sign's grammar over one alphabet.
    pub(crate) mod $mod {
      use tokora::logos::Logos;

      use super::Rule;

      /// A lexeme a `-` begins, by the rule that matched it. No rule has a handler, a hook or
      /// a state, so a scan charges nothing and refuses nothing.
      #[derive(Logos, Clone, Copy, Debug, Eq, PartialEq)]
      #[logos(crate = tokora::logos, utf8 = $utf8)]
      $(#[logos(subpattern $sub = $sub_pattern)])*
      pub(crate) enum Token {
        $(
          $(#[$kind($pattern, |_lexer| Rule::$tag)])*
          $variant(Rule),
        )*
      }

      impl Token {
        /// The rule that matched.
        #[inline(always)]
        pub(crate) const fn rule(self) -> Rule {
          match self {
            $(Self::$variant(rule))|* => rule,
          }
        }
      }
    }
  };
  (@emit rules
    [$($sub:ident = $sub_pattern:literal),* $(,)?]
    {$(
      $variant:ident {$(
        $kind:ident $pattern:literal => $tag:ident $(($handler:ident [$($arg:tt)*]))?
      ),* $(,)?}
    ),* $(,)?}
  ) => {
    /// The rule of the sign's grammar that matched at a `-`, one for each rule.
    ///
    /// The lossless grammar's `-` callback maps each to the hook and the handler of the rule's
    /// unsigned twin. A class is not enough: `-1.` and `-1.5` are both a float, and their rules
    /// run different handlers.
    #[derive(Clone, Copy, Debug, Eq, PartialEq)]
    pub(crate) enum Rule {
      $($(
        #[doc = concat!("The rule `", $pattern, "`.")]
        $tag,
      )*)*
    }
  };
}

number_token_impl!(str_number(char, str, true));
number_token_impl!(slice_number(u8, slice, false));

/// The sign's grammar: the lossless grammar reads a `-` with it.
///
/// The lossless grammar matches a `-` alone, and its callback lexes from the `-` with this grammar,
/// which holds every rule a `-` can begin: the bare `-` and every signed number rule, the
/// syntactic instances' own. So its longest match at a `-` is the one the full grammar would make.
/// It answers the rule's tag and its extent, and the callback then runs that rule's hook and
/// handler on the lossless lexer itself.
pub(crate) mod sign {
  number_token_impl!(rules);
  number_token_impl!(sign str(true));
  number_token_impl!(sign slice(false));
}
