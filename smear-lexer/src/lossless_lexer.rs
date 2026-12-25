//! The lossless lexer both dialects ship, declared once.

use core::{fmt, marker::PhantomData};

use tokora::lexer::FromLogos;

use tokora::{Aside, Scan, lexer::LogosLexer};

/// The lexer behind both dialects' `LosslessLexer`: what tokora makes of a Logos grammar, under a
/// name of this crate's.
///
/// Each dialect aliases this at its own vocabulary, which is the name to reach it by:
/// [`graphql::lossless::LosslessLexer`](crate::graphql::lossless::LosslessLexer) and
/// [`graphqlx::lossless::LosslessLexer`](crate::graphqlx::lossless::LosslessLexer). It is a name and
/// has no value: [`Tokens`](crate::Tokens) lexes a source with it, and a parser's input reads one by
/// it.
///
/// # A ceiling holds for whoever lexes
///
/// Every item comes out of one function, which checks the state behind it. An item behind which a
/// ceiling of the [limits](crate::limits::LosslessLimits) is passed is given as an error, and none
/// comes after it: [`Tokens::halt`](crate::Tokens::halt) names its place. The Logos lexer below, which
/// knows of no ceiling and would go on, is nowhere handed out.
#[cfg_attr(
  feature = "graphql",
  doc = r#"
```
use smear_lexer::{Tokens, graphql::lossless::LosslessLexer, limits::LosslessLimits};

let limits = LosslessLimits::default().with_max_tokens(0);
let mut tokens = Tokens::<LosslessLexer>::resume("---", 0, limits);
assert_eq!(tokens.by_ref().count(), 1);
assert!(tokens.halt().is_some());
```
"#
)]
#[cfg_attr(
  feature = "graphqlx",
  doc = r#"
```
use smear_lexer::{
  Tokens,
  graphqlx::lossless::{LosslessLexer, LosslessState},
  limits::LosslessLimits,
};

let limits = LosslessLimits::default().with_max_tokens(0);
let mut tokens = Tokens::<LosslessLexer>::resume("---", 0, LosslessState::new(limits));
assert_eq!(tokens.by_ref().count(), 1);
assert!(tokens.halt().is_some());
```
"#
)]
#[cfg_attr(
  all(feature = "graphql", feature = "packvec_0_2"),
  doc = r#"
# A packvec budget that cannot hold any length is refused

The lossless token copies the borrowed text of each lexeme into a packvec handle, so the handle's
budget must take any length: it must be `packvec::SharedSize`. A one-word budget such as `U8`
cannot, and a lexer over it would panic on a valid token past its inline capacity, so it is refused
as a token type and no lexer exists for it. Each fence names `FromLogos` for one payload, which is
what `LosslessLexer` asks of its token, and the control names it for budgets that do take any length.

```compile_fail,E0277
# use smear_lexer::{graphql::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Vec as PackVec, typenum::U8};
fn lexes<'a, T: FromLogos<'a>>() {}
// error[E0277]: the trait bound `LosslessToken<Vec<u8, U8>>: FromLogos<'_>` is not satisfied
lexes::<LosslessToken<PackVec<u8, U8>>>();
```

```compile_fail,E0277
# use smear_lexer::{graphql::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Utf8Vec, typenum::U8};
fn lexes<'a, T: FromLogos<'a>>() {}
// error[E0277]: the trait bound `LosslessToken<Utf8Vec<U8>>: FromLogos<'_>` is not satisfied
lexes::<LosslessToken<Utf8Vec<U8>>>();
```

The control, over the same bound, which must compile: the default budget, the empty one and a wide
one, for both payloads.

```
# use smear_lexer::{graphql::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Utf8Bytes, Utf8Vec, Vec as PackVec, typenum::{U0, U64}};
fn lexes<'a, T: FromLogos<'a>>() {}
lexes::<LosslessToken<PackVec<u8>>>();
lexes::<LosslessToken<PackVec<u8, U0>>>();
lexes::<LosslessToken<PackVec<u8, U64>>>();
lexes::<LosslessToken<Utf8Bytes>>();
lexes::<LosslessToken<Utf8Vec<U0>>>();
lexes::<LosslessToken<Utf8Vec<U64>>>();
```
"#
)]
#[cfg_attr(
  all(feature = "graphqlx", feature = "packvec_0_2"),
  doc = r#"
# The same packvec budget is refused at GraphQLx

The two dialects build their handles alike, and each has its own copy of the token, so each is
fenced.

```compile_fail,E0277
# use smear_lexer::{graphqlx::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Vec as PackVec, typenum::U8};
fn lexes<'a, T: FromLogos<'a>>() {}
// error[E0277]: the trait bound `LosslessToken<Vec<u8, U8>>: FromLogos<'_>` is not satisfied
lexes::<LosslessToken<PackVec<u8, U8>>>();
```

```compile_fail,E0277
# use smear_lexer::{graphqlx::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Utf8Vec, typenum::U8};
fn lexes<'a, T: FromLogos<'a>>() {}
// error[E0277]: the trait bound `LosslessToken<Utf8Vec<U8>>: FromLogos<'_>` is not satisfied
lexes::<LosslessToken<Utf8Vec<U8>>>();
```

The control, over the same bound, which must compile: the default budget, the empty one and a wide
one, for both payloads.

```
# use smear_lexer::{graphqlx::lossless::LosslessToken, tokora::lexer::FromLogos};
# use packvec_0_2::{Utf8Bytes, Utf8Vec, Vec as PackVec, typenum::{U0, U64}};
fn lexes<'a, T: FromLogos<'a>>() {}
lexes::<LosslessToken<PackVec<u8>>>();
lexes::<LosslessToken<PackVec<u8, U0>>>();
lexes::<LosslessToken<PackVec<u8, U64>>>();
lexes::<LosslessToken<Utf8Bytes>>();
lexes::<LosslessToken<Utf8Vec<U0>>>();
lexes::<LosslessToken<Utf8Vec<U64>>>();
```
"#
)]
pub struct LosslessLexer<'inp, T>(PhantomData<fn(&'inp ()) -> T>);

impl<T> fmt::Debug for LosslessLexer<'_, T> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("LosslessLexer")
  }
}

impl<'inp, T> tokora::Lexer<'inp> for LosslessLexer<'inp, T>
where
  T: FromLogos<'inp>,
  LogosLexer<'inp, T>: tokora::Lexer<'inp, Token = T>,
{
  type Offset = tokora::OffsetOf<'inp, LogosLexer<'inp, T>>;
  type Source = <LogosLexer<'inp, T> as tokora::Lexer<'inp>>::Source;
  type Token = T;
  type State = <LogosLexer<'inp, T> as tokora::Lexer<'inp>>::State;
  type Scratch = <LogosLexer<'inp, T> as tokora::Lexer<'inp>>::Scratch;
  type Span = <LogosLexer<'inp, T> as tokora::Lexer<'inp>>::Span;

  // It hands its scan on, so without this a loop over the tokens of a text calls it for each.
  #[inline(always)]
  fn scan(
    src: &'inp Self::Source,
    at: Self::Offset,
    state: &mut Self::State,
    out: &mut Aside<T, tokora::LexErrorOf<'inp, Self>>,
    scratch: &mut Self::Scratch,
  ) -> Scan<tokora::KindOf<'inp, Self>, Self::Offset> {
    LogosLexer::<'inp, T>::scan(src, at, state, out, scratch)
  }

  #[inline]
  fn token(kind: tokora::KindOf<'inp, Self>, text: tokora::SliceOf<'inp, Self>) -> T {
    LogosLexer::<'inp, T>::token(kind, text)
  }
}

#[cfg(all(test, feature = "packvec_0_2"))]
mod tests;
