//! Token atoms: committed and declining parsers for GraphQL punctuators, for
//! identifiers, and for keywords.
//!
//! Each atom is a thin wrapper over the matching tokora parser. The committed form
//! (e.g. [`at`], [`ident`], [`keyword_exact`]) consumes the token and errors on
//! anything else; the declining form (e.g. [`try_at`], [`try_ident`],
//! [`try_keyword_exact`]) consumes it only when it is next and otherwise declines
//! without touching the input.

use tokora::{
  InputRef, Lexer, ParseAttempt, ParseInput, TryParseInput,
  error::{UnexpectedEot, UnexpectedToken},
  token::{IdentifierToken, KeywordToken, PunctuatorToken},
  types::{Ident, Keyword},
};

use super::{Equivalent, ErrorOf, ParseCtx, SliceOf};

macro_rules! punct_atoms {
  ($($fn_name:ident / $try_fn_name:ident => $Ty:ident),+ $(,)?) => {
    $(
      #[doc = concat!("Commits to the `", stringify!($Ty), "` punctuator; errors on anything else.")]
      #[inline]
      pub fn $fn_name<'inp, L, Ctx, Lang>(
        inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
      ) -> Result<tokora::punct::$Ty<L::Span, (), Lang>, ErrorOf<'inp, L, Ctx, Lang>>
      where
        L: Lexer<'inp>,
        L::Token: PunctuatorToken<'inp>,
        Ctx: ParseCtx<'inp, L, Lang>,
        Lang: ?Sized,
      {
        tokora::punct::$Ty::parse(inp)
      }

      #[doc = concat!("Declines (no tokens consumed) unless the next token is `", stringify!($Ty), "`.")]
      #[inline]
      pub fn $try_fn_name<'inp, L, Ctx, Lang>(
        inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
      ) -> Result<ParseAttempt<tokora::punct::$Ty<L::Span, (), Lang>>, ErrorOf<'inp, L, Ctx, Lang>>
      where
        L: Lexer<'inp>,
        L::Token: PunctuatorToken<'inp>,
        Ctx: ParseCtx<'inp, L, Lang>,
        Lang: ?Sized,
      {
        tokora::punct::$Ty::try_parse(inp)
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

/// The identifier lexer `L` yields, over its source slice and span, tagged with
/// language `Lang` — the value both identifier atoms produce.
pub type IdentOf<'inp, L, Lang = ()> = Ident<SliceOf<'inp, L>, <L as Lexer<'inp>>::Span, Lang>;

/// Commits to an identifier; errors on anything else.
#[inline]
pub fn ident<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
) -> Result<IdentOf<'inp, L, Lang>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: IdentifierToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
{
  Ident::parse(inp)
}

/// Declines (no tokens consumed) unless the next token is an identifier.
#[inline]
pub fn try_ident<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
) -> Result<ParseAttempt<IdentOf<'inp, L, Lang>>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: IdentifierToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
{
  Ident::try_parse(inp)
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
/// `true`, `false`, or `null` — consuming whatever token is next either way,
/// exactly like [`ident`]'s commit discipline.
#[inline]
pub fn enum_value<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
) -> Result<IdentOf<'inp, L, Lang>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: IdentifierToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
  SliceOf<'inp, L>: Equivalent<str>,
{
  // `next_or_stop`, not `next`: this is a committed leaf whose `None` arm below synthesises a
  // plain `UnexpectedEot`, and `next`'s contract folds a terminal scanner stop into that same
  // `None` — smear issue #177. The atom is shared by both dialects, so the one line covers the
  // `EnumValue` and `EnumValueDefinition` positions in each.
  match inp.next_or_stop()? {
    Some(spanned) => {
      if spanned.data().is_identifier() {
        let text = inp.slice();
        if is_excluded_from_enum_value(&text) {
          let (span, tok) = spanned.into_components();
          Err(UnexpectedToken::of(span).with_found(tok).into())
        } else {
          Ok(tokora::types::Ident::new(spanned.into_span(), text))
        }
      } else {
        let (span, tok) = spanned.into_components();
        Err(UnexpectedToken::of(span).with_found(tok).into())
      }
    }
    // Fully qualified so the `Span` trait need not join this module's imports.
    None => Err(UnexpectedEot::eot_of(tokora::Span::end(inp.span())).into()),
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
pub fn try_enum_value<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
) -> Result<ParseAttempt<IdentOf<'inp, L, Lang>>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: IdentifierToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
  SliceOf<'inp, L>: Equivalent<str>,
{
  let mut failed = None;
  let accepted = inp.attempt(|inp| match try_ident(inp) {
    Ok(ParseAttempt::Accept(id)) if !is_excluded_from_enum_value(id.source_ref()) => Some(id),
    Ok(_) => None,
    Err(err) => {
      failed = Some(err);
      None
    }
  });
  match failed {
    Some(err) => Err(err),
    None => Ok(match accepted {
      Some(id) => ParseAttempt::Accept(id),
      None => ParseAttempt::Decline,
    }),
  }
}

/// The keyword payload both keyword atoms produce: the token `L` yields for the
/// matched keyword, carried with its span and tagged with language `Lang`.
///
/// Unlike [`IdentOf`], the payload's source is the whole matched token rather
/// than a source slice, mirroring the non-sliced tokora keyword parser the atoms
/// delegate to.
pub type KeywordOf<'inp, L, Lang = ()> =
  tokora::types::Keyword<<L as Lexer<'inp>>::Token, <L as Lexer<'inp>>::Span, Lang>;

/// Commits to the keyword whose spelling equals `kw`; errors on any other token.
#[inline]
pub fn keyword_exact<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  kw: &'static str,
) -> Result<KeywordOf<'inp, L, Lang>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: KeywordToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
{
  Keyword::parse_exact(&kw).parse_input(inp)
}

/// Declines (no tokens consumed) unless the next token is the keyword whose
/// spelling equals `kw`.
#[inline]
pub fn try_keyword_exact<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  kw: &'static str,
) -> Result<ParseAttempt<KeywordOf<'inp, L, Lang>>, ErrorOf<'inp, L, Ctx, Lang>>
where
  L: Lexer<'inp>,
  L::Token: KeywordToken<'inp>,
  Ctx: ParseCtx<'inp, L, Lang>,
  Lang: ?Sized,
{
  Keyword::try_parse_exact(&kw).try_parse_input(inp)
}

// Every item in `tests.rs` needs a dialect: the atoms are driven through a concrete
// `SyntacticLexer`, and the two that exist are GraphQL's and GraphQLx's. With neither on, the
// module compiles to its imports, one unconstructed error type and one uncalled helper, which
// `-D warnings` reads as four errors. `cfg(test)` alone said the tests exist in any `parser`
// build; they do not, and until #136 the self dev-dependency's missing `default-features = false`
// meant no `parser`-without-a-dialect test build was ever produced to say so.
#[cfg(all(
  test,
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
mod tests;
