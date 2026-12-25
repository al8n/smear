//! Token atoms: committed and declining parsers for GraphQL punctuators, for
//! identifiers, and for keywords.
//!
//! The committed form (e.g. [`at`], [`ident`], [`keyword_exact`]) takes the token and errors on
//! anything else; the declining form (e.g. [`try_at`], [`try_ident`],
//! [`try_keyword_exact`]) takes it if it is next and declines otherwise. A token that is not the
//! one asked for stays where it stands, with either form: whoever recovers finds it there.
//!
//! [`typed_keyword_atom`](crate::typed_keyword_atom) turns a spelling into a committed/declining
//! atom pair that maps the matched keyword onto a dialect's typed keyword node; the macro
//! definition stays generic, so a dialect assembly supplies the concrete node
//! type at the invocation site.

use tokora::{
  Context, Failure, FailureOf, Input, Lexer, PResult, ParseAttempt, ParseInput, SliceOf,
  TryParseInput,
  combinator::{keyword_exact as exactly, punct},
  error::{TokenHint, UnexpectedEot, UnexpectedToken},
  problem::{UnexpectedEndOf, UnexpectedTokenOf},
  punct::Punct,
  token::{IdentifierToken, KeywordToken},
  types::Ident,
};

use super::Equivalent;

type Token<'inp, C> = <<C as Context<'inp>>::Lexer as Lexer<'inp>>::Token;
type Span<'inp, C> = <<C as Context<'inp>>::Lexer as Lexer<'inp>>::Span;
type Text<'inp, C> = SliceOf<'inp, <C as Context<'inp>>::Lexer>;

macro_rules! punct_atoms {
  ($($fn_name:ident / $try_fn_name:ident => $Ty:ident),+ $(,)?) => {
    $(
      #[doc = concat!("Commits to the `", stringify!($Ty), "` punctuator; errors on anything else.")]
      #[inline]
      pub fn $fn_name<'inp, C>(
        inp: &mut Input<'inp, C>,
      ) -> PResult<'inp, tokora::punct::$Ty<Span<'inp, C>, (), C::Lang>, C>
      where
        C: Context<'inp>,
        C::Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
        tokora::punct::$Ty: Punct<
          'inp,
          Token<'inp, C>,
          At<Span<'inp, C>, C::Lang> = tokora::punct::$Ty<Span<'inp, C>, (), C::Lang>,
        >,
      {
        punct::<tokora::punct::$Ty, _>().parse_input(inp)
      }

      #[doc = concat!("Declines (no tokens consumed) unless the next token is `", stringify!($Ty), "`.")]
      #[inline]
      pub fn $try_fn_name<'inp, C>(
        inp: &mut Input<'inp, C>,
      ) -> PResult<'inp, ParseAttempt<tokora::punct::$Ty<Span<'inp, C>, (), C::Lang>>, C>
      where
        C: Context<'inp>,
        tokora::punct::$Ty: Punct<
          'inp,
          Token<'inp, C>,
          At<Span<'inp, C>, C::Lang> = tokora::punct::$Ty<Span<'inp, C>, (), C::Lang>,
        >,
      {
        punct::<tokora::punct::$Ty, _>().try_parse_input(inp)
      }
    )+
  };
}

punct_atoms!(
  at / try_at => At,
  asterisk / try_asterisk => Asterisk,
  colon / try_colon => Colon,
  dollar / try_dollar => Dollar,
  equal / try_equal => Equal,
  bang / try_bang => Exclamation,
  plus / try_plus => Plus,
  minus / try_minus => Hyphen,
  pipe / try_pipe => Pipe,
  ampersand / try_ampersand => Ampersand,
  lbrace / try_lbrace => OpenBrace,
  rbrace / try_rbrace => CloseBrace,
  lbracket / try_lbracket => OpenBracket,
  rbracket / try_rbracket => CloseBracket,
  lparen / try_lparen => OpenParen,
  rparen / try_rparen => CloseParen,
  langle / try_langle => OpenAngle,
  rangle / try_rangle => CloseAngle,
  fat_arrow / try_fat_arrow => FatArrow,
  double_colon / try_double_colon => DoubleColon,
  spread / try_spread => Spread,
  tilde / try_tilde => Tilde,
  caret / try_caret => Caret,
  comma / try_comma => Comma,
);

/// The identifier that context `C`'s lexer yields, over its source slice and span, tagged with the
/// context's language — the value both identifier atoms produce.
pub type IdentOf<'inp, C> = Ident<Text<'inp, C>, Span<'inp, C>, <C as Context<'inp>>::Lang>;

/// Takes the next token if it is an identifier whose text `fits`.
#[inline]
fn eat_ident<'inp, C>(
  inp: &mut Input<'inp, C>,
  fits: impl FnOnce(&Text<'inp, C>) -> bool,
) -> PResult<'inp, Option<IdentOf<'inp, C>>, C>
where
  C: Context<'inp>,
  Token<'inp, C>: IdentifierToken<'inp>,
{
  let Some(head) = inp.head()? else {
    return Ok(None);
  };
  let text = head.text();
  let is_ident = inp.head_satisfies(IdentifierToken::is_identifier)? && fits(&text);
  Ok(is_ident.then(|| Ident::new(inp.take(), text)))
}

/// The error for the next token, which is not what was asked for, or for the end of the source. The
/// token stays.
#[cold]
fn refuse_next<'inp, C>(inp: &mut Input<'inp, C>) -> FailureOf<'inp, C>
where
  C: Context<'inp>,
  C::Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
{
  let refused = inp.peek_head_map(|token| -> UnexpectedTokenOf<'inp, C> {
    UnexpectedToken::of(token.span.clone()).with_found(token.data.clone())
  });
  match refused {
    Ok(Some(refused)) => Failure::new(refused),
    Ok(None) => {
      let end: UnexpectedEndOf<'inp, C> =
        UnexpectedEot::maybe_expected_of(inp.offset(), None, TokenHint, None);
      Failure::new(end)
    }
    Err(failure) => failure,
  }
}

/// Commits to an identifier; errors on anything else, which stays.
#[inline]
pub fn ident<'inp, C>(inp: &mut Input<'inp, C>) -> PResult<'inp, IdentOf<'inp, C>, C>
where
  C: Context<'inp>,
  C::Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
  Token<'inp, C>: IdentifierToken<'inp>,
{
  match eat_ident(inp, |_| true)? {
    Some(ident) => Ok(ident),
    None => Err(refuse_next(inp)),
  }
}

/// Declines (no tokens consumed) unless the next token is an identifier.
#[inline]
pub fn try_ident<'inp, C>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<IdentOf<'inp, C>>, C>
where
  C: Context<'inp>,
  Token<'inp, C>: IdentifierToken<'inp>,
{
  eat_ident(inp, |_| true).map(ParseAttempt::from)
}

/// Returns `true` for the three spellings the spec excludes from `EnumValue`:
/// `true`, `false`, and `null`.
#[inline]
fn is_excluded_from_enum_value<S>(text: &S) -> bool
where
  S: Equivalent<str>,
{
  text.equivalent("true") || text.equivalent("false") || text.equivalent("null")
}

/// Commits to an `EnumValue`: a `Name` that is not `true`, `false`, or `null`.
/// This is an `EnumValue`-specific exclusion from an otherwise unreserved name, so soft
/// keywords such as `enum`/`type` parse here exactly as [`ident`] accepts
/// them. The same exclusion governs the `Name` that `EnumValueDefinition`
/// introduces, so this atom backs both positions.
///
/// Errors on a non-identifier token, end of input, or an identifier spelled
/// `true`, `false`, or `null`. The token stays then, as it does with [`ident`].
#[inline]
pub fn enum_value<'inp, C>(inp: &mut Input<'inp, C>) -> PResult<'inp, IdentOf<'inp, C>, C>
where
  C: Context<'inp>,
  C::Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
  Token<'inp, C>: IdentifierToken<'inp>,
  Text<'inp, C>: Equivalent<str>,
{
  match eat_ident(inp, |text| !is_excluded_from_enum_value(text))? {
    Some(ident) => Ok(ident),
    None => Err(refuse_next(inp)),
  }
}

/// Declines (no tokens consumed) unless the next token is an `EnumValue`: an
/// identifier that is not spelled `true`, `false`, or `null`. See
/// [`enum_value`] for the exclusion rule this enforces — `Name` but not those
/// three spellings, serving both the `EnumValue` production and
/// `EnumValueDefinition` — and [`try_ident`] for the declining discipline this
/// mirrors, including on the three excluded spellings, which decline exactly
/// as a non-identifier token would (nothing consumed either way).
#[inline]
pub fn try_enum_value<'inp, C>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<IdentOf<'inp, C>>, C>
where
  C: Context<'inp>,
  Token<'inp, C>: IdentifierToken<'inp>,
  Text<'inp, C>: Equivalent<str>,
{
  eat_ident(inp, |text| !is_excluded_from_enum_value(text)).map(ParseAttempt::from)
}

/// The keyword payload both keyword atoms produce: the token that the context's lexer yields for
/// the matched keyword, carried with its span and tagged with the context's language.
///
/// Unlike [`IdentOf`], the payload's source is the whole matched token rather
/// than a source slice, mirroring the tokora keyword parser the atoms delegate to.
pub type KeywordOf<'inp, C> =
  tokora::types::Keyword<Token<'inp, C>, Span<'inp, C>, <C as Context<'inp>>::Lang>;

/// Commits to the keyword whose spelling equals `kw`; errors on any other token, which stays.
#[inline]
pub fn keyword_exact<'inp, C>(
  inp: &mut Input<'inp, C>,
  kw: &'static str,
) -> PResult<'inp, KeywordOf<'inp, C>, C>
where
  C: Context<'inp>,
  C::Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
  Token<'inp, C>: KeywordToken<'inp>,
{
  exactly(kw).parse_input(inp)
}

/// Declines (no tokens consumed) unless the next token is the keyword whose
/// spelling equals `kw`.
#[inline]
pub fn try_keyword_exact<'inp, C>(
  inp: &mut Input<'inp, C>,
  kw: &'static str,
) -> PResult<'inp, ParseAttempt<KeywordOf<'inp, C>>, C>
where
  C: Context<'inp>,
  Token<'inp, C>: KeywordToken<'inp>,
{
  exactly(kw).try_parse_input(inp)
}

/// Generates a committed/declining atom pair for one keyword spelling, mapping
/// the matched keyword onto a dialect's typed keyword node.
///
/// Each `name / try_name => "kw" => Ty` arm produces `name`, which commits to the
/// keyword spelled `"kw"` and returns `Ty` (erroring on anything else), and
/// `try_name`, which declines without consuming input unless `"kw"` is next. `Ty`
/// must expose a `new(SimpleSpan) -> Ty` constructor, which the atoms feed the
/// matched keyword's span; the generated atoms therefore require the lexer's span
/// to be [`SimpleSpan`](tokora::SimpleSpan).
///
/// The definition names no concrete keyword node, so a dialect assembly plugs in
/// its own `Ty` at the invocation site.
#[macro_export]
macro_rules! typed_keyword_atom {
  ($($fn_name:ident / $try_fn_name:ident => $kw:literal => $Ty:path),+ $(,)?) => {
    $(
      #[doc = ::core::concat!(
        "Commits to the `", $kw, "` keyword and returns its typed node; errors on anything else."
      )]
      #[inline]
      pub fn $fn_name<'inp, C>(
        inp: &mut $crate::lexer::tokora::Input<'inp, C>,
      ) -> $crate::lexer::tokora::PResult<'inp, $Ty, C>
      where
        C: $crate::lexer::tokora::Context<
          'inp,
          Lexer: $crate::lexer::tokora::Lexer<
            'inp,
            Token: ::tokora::token::KeywordToken<'inp>,
            Span = ::tokora::SimpleSpan,
          >,
        >,
        C::Error: ::core::convert::From<$crate::lexer::tokora::problem::UnexpectedTokenOf<'inp, C>>
          + ::core::convert::From<$crate::lexer::tokora::problem::UnexpectedEndOf<'inp, C>>,
      {
        $crate::combinator::keyword_exact(inp, $kw).map(|kw| <$Ty>::new(kw.span()))
      }

      #[doc = ::core::concat!(
        "Declines (no tokens consumed) unless the next token is the `", $kw,
        "` keyword, whose typed node it then returns."
      )]
      #[inline]
      pub fn $try_fn_name<'inp, C>(
        inp: &mut $crate::lexer::tokora::Input<'inp, C>,
      ) -> $crate::lexer::tokora::PResult<'inp, $crate::lexer::tokora::ParseAttempt<$Ty>, C>
      where
        C: $crate::lexer::tokora::Context<
          'inp,
          Lexer: $crate::lexer::tokora::Lexer<
            'inp,
            Token: ::tokora::token::KeywordToken<'inp>,
            Span = ::tokora::SimpleSpan,
          >,
        >,
      {
        $crate::combinator::try_keyword_exact(inp, $kw)
          .map(|attempt| attempt.map(|kw| <$Ty>::new(kw.span())))
      }
    )+
  };
}

// Every item in `tests.rs` needs a dialect: the atoms are driven through a concrete
// `SyntacticLexer`, and the two that exist are GraphQL's and GraphQLx's. With neither on, the
// module compiles to its imports, one unconstructed error type and one uncalled helper, which
// `-D warnings` reads as four errors.
#[cfg(all(
  test,
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
mod tests;
