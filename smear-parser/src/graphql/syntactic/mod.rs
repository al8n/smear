//! The GraphQL dialect's grammar productions.
//!
//! A production is a function over [`GraphqlInput`] and generic in one thing, the context it runs
//! in. [`GraphqlContext`] is what a production asks of that, and says it in one place: which lexer
//! reads the source, over `str`, `[u8]` or one of the source wrappers it supports, and into what the
//! errors of a production go. Whatever fits is such a context, with nothing to implement.
//!
//! [`parse`] and [`parse_with`] run a production over a source and end at its first error. A
//! consumer that goes on after one, or stops earlier, names a context of its own and drives an
//! input.
//!
//! GraphQL AST types expose associated `graphql` entry points keyed by their source slice, which
//! the context's source has to give.
//!
//! The module name reflects the driving lexer the syntactic suite pairs these productions with; the
//! productions themselves are purely syntactic, and lossless structure is the `lossless` module's
//! concern.

use smear_lexer::{
  graphql::{
    ContextualKeyword,
    keyword::contextual_keyword,
    syntactic::{SyntacticLexer, SyntacticLimits, SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{
    Context, Failure, FailureOf, FatalContext, Input, Lexer, PResult, ParseAttempt,
    problem::{UnclosedOf, UnexpectedEndOf, UnexpectedTokenOf},
    punct::{Pair, Punct},
  },
};
use tokora::{SimpleSpan, Slice, Source};

use super::GraphQL;
use crate::{
  graphql::{
    ast,
    error::{Expectation, GraphqlError as Error, GraphqlErrors},
  },
  value::Leaf,
};

/// The concrete lexer used by GraphQL syntactic productions over `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlLexer<'inp, Src: ?Sized> = SyntacticLexer<'inp, Src>;

/// The source slice emitted by [`GraphqlLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlSlice<'inp, Src: Source<usize> + ?Sized> = <Src as Source<usize>>::Slice<'inp>;

/// The concrete token emitted by [`GraphqlLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlToken<'inp, Src: Source<usize> + ?Sized> = SyntacticToken<GraphqlSlice<'inp, Src>>;

/// The error that a GraphQL syntactic production in context `C` ends with.
#[allow(type_alias_bounds)]
pub type GraphqlError<'inp, C: Context<'inp>> = C::Error;

/// A GraphQL syntactic parser input in context `C`.
#[allow(type_alias_bounds)]
pub type GraphqlInput<'inp, C: Context<'inp>> = Input<'inp, C>;

/// The context of a parse over `Src` that ends at its first error: what [`parse`] runs a production
/// in.
#[allow(type_alias_bounds)]
pub type GraphqlFatalContext<'inp, Src: Source<usize> + ?Sized> =
  FatalContext<'inp, GraphqlLexer<'inp, Src>, GraphqlErrors<GraphqlSlice<'inp, Src>>, GraphQL>;

/// What a GraphQL syntactic production asks of the context it runs in, and all of it.
///
/// The lexer gives this dialect's tokens, and the error takes each thing that a production can find
/// wrong with a text: what the dialect finds itself, as an
/// [`Error`](crate::graphql::error::Error), and what tokora's parsers of one token and of what
/// stands between two marks find.
///
/// Every context that fits is one:
///
/// ```rust,ignore
/// fn greeting<'inp, C: GraphqlContext<'inp>>(
///   inp: &mut GraphqlInput<'inp, C>,
/// ) -> PResult<'inp, (Name<C::Slice>, Name<C::Slice>), C> {
///   Ok((Name::graphql(inp)?, Name::graphql(inp)?))
/// }
/// ```
pub trait GraphqlContext<'inp>:
  Context<
    'inp,
    Lang = GraphQL,
    Lexer: Lexer<
      'inp,
      Token = SyntacticToken<<Self as GraphqlContext<'inp>>::Slice>,
      Source: Source<usize, Slice<'inp> = <Self as GraphqlContext<'inp>>::Slice>,
      Offset = usize,
      Span = SimpleSpan,
    >,
    Error: From<Error<<Self as GraphqlContext<'inp>>::Slice>>
             + From<UnexpectedTokenOf<'inp, Self>>
             + From<UnexpectedEndOf<'inp, Self>>
             + From<UnclosedOf<'inp, Self>>,
  >
{
  /// A piece of the source, as an AST node holds it.
  type Slice: Slice<'inp> + Clone + Leaf + AsRef<[u8]> + 'inp;
}

impl<'inp, C, S> GraphqlContext<'inp> for C
where
  S: Slice<'inp> + Clone + Leaf + AsRef<[u8]> + 'inp,
  C: Context<
      'inp,
      Lang = GraphQL,
      Lexer: Lexer<
        'inp,
        Token = SyntacticToken<S>,
        Source: Source<usize, Slice<'inp> = S>,
        Offset = usize,
        Span = SimpleSpan,
      >,
      Error: From<Error<S>>
               + From<UnexpectedTokenOf<'inp, C>>
               + From<UnexpectedEndOf<'inp, C>>
               + From<UnclosedOf<'inp, C>>,
    >,
{
  type Slice = S;
}

pub mod argument;
pub mod definition;
pub mod directive;
pub mod document;
pub mod executable;
pub mod selection;
pub mod ty;
pub mod value;

pub use document::{definition, definition_or_extension, described_definition, document};

// The suite's three document roots, side by side. Each was already `pub` where it is defined —
// [`document::document`], [`definition::type_system_document`],
// [`executable::executable_document`] — but only the mixed one was hoisted here, so the two
// alternates read as internals of the modules they happen to live in. They are the syntactic
// counterparts of `lossless`'s `parse_document`, `parse_type_system_document` and
// `parse_executable_document`, and a consumer choosing a root should find all three in one place
// (smear issue #67).
pub use definition::type_system_document;
pub use executable::executable_document;

/// Runs `production` over `source` and gives what it gives, or its first error.
///
/// `production` is one of this suite's functions, an AST type's `graphql`, or a closure over an
/// input. It need not come to the end of `source`; the three document roots do.
///
/// ```rust,ignore
/// use smear::parser::graphql::syntactic;
///
/// let document = syntactic::parse(syntactic::executable_document, "{ user { id } }")?;
/// assert_eq!(document.definitions().len(), 1);
/// ```
///
/// The nesting of brackets is held to [`SyntacticLimits`]'s default: see [`parse_with`].
#[inline]
pub fn parse<'inp, Src, T>(
  production: impl FnOnce(
    &mut GraphqlInput<'inp, GraphqlFatalContext<'inp, Src>>,
  ) -> PResult<'inp, T, GraphqlFatalContext<'inp, Src>>,
  source: &'inp Src,
) -> Result<T, GraphqlErrors<GraphqlSlice<'inp, Src>>>
where
  Src: Source<usize> + ?Sized + 'inp,
  GraphqlSlice<'inp, Src>: Clone,
  GraphqlLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlToken<'inp, Src>,
      State = SyntacticLimits,
      Offset = usize,
      Span = SimpleSpan,
    >,
{
  parse_with(production, source, SyntacticLimits::new())
}

/// As [`parse`], with the nesting of brackets held to `limits`.
#[inline]
pub fn parse_with<'inp, Src, T>(
  production: impl FnOnce(
    &mut GraphqlInput<'inp, GraphqlFatalContext<'inp, Src>>,
  ) -> PResult<'inp, T, GraphqlFatalContext<'inp, Src>>,
  source: &'inp Src,
  limits: SyntacticLimits,
) -> Result<T, GraphqlErrors<GraphqlSlice<'inp, Src>>>
where
  Src: Source<usize> + ?Sized + 'inp,
  GraphqlSlice<'inp, Src>: Clone,
  GraphqlLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlToken<'inp, Src>,
      State = SyntacticLimits,
      Offset = usize,
      Span = SimpleSpan,
    >,
{
  let mut input = Input::with(source, limits, Default::default(), Default::default());
  production(&mut input).map_err(Failure::into_error)
}

// ── what the productions share ──────────────────────────────────────────────────────────────────

/// Refuses the head, which is not `expected` and stays, or the end of the source in its place. A
/// stop of the input is given as what it is.
#[cold]
#[inline(never)]
fn unexpected<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let end = inp.offset();
  Failure::new(match inp.head() {
    Ok(Some(head)) => Error::unexpected_token(head.kind(), expected, head.span()),
    Ok(None) => Error::maybe_unexpected_token(None, expected, SimpleSpan::new(end, end)),
    Err(failure) => return failure,
  })
}

/// As [`unexpected`], where the end of the source is told as that and not as a missing `expected`.
#[cold]
#[inline(never)]
fn unexpected_or_end<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let end = inp.offset();
  match inp.is_end() {
    Ok(true) => Failure::new(Error::unexpected_end_of_input(SimpleSpan::new(end, end))),
    Ok(false) => unexpected(inp, expected),
    Err(failure) => failure,
  }
}

/// Takes the head, whose refusal is `refused`: a committed production of one token takes the token
/// that it gets.
#[cold]
#[inline(never)]
fn take_refused<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  refused: FailureOf<'inp, C>,
) -> FailureOf<'inp, C> {
  match inp.next() {
    Ok(_) => refused,
    Err(failure) => failure,
  }
}

/// Takes the token of `kind`, which an error calls `expected`.
#[inline(always)]
fn take<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  kind: Kind,
  expected: Expectation,
) -> PResult<'inp, SimpleSpan, C> {
  match inp.eat(kind)? {
    Some(span) => Ok(span),
    None => Err(unexpected(inp, expected)),
  }
}

/// Takes a name.
#[inline(always)]
fn take_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ast::Name<C::Slice>, C> {
  let span = take(inp, Kind::Identifier, Expectation::Name)?;
  Ok(ast::Name::new(span, inp.text(&span)))
}

/// Takes a name if one is there.
#[inline(always)]
fn eat_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ast::Name<C::Slice>>, C> {
  Ok(match inp.eat(Kind::Identifier)? {
    Some(span) => Some(ast::Name::new(span, inp.text(&span))),
    None => None,
  })
}

/// The keyword that the head spells, if it is a name that spells one.
#[inline(always)]
fn peek_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ContextualKeyword>, C> {
  Ok(match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier => contextual_keyword(head.text().as_ref()),
    _ => None,
  })
}

/// Takes `keyword`.
#[inline]
fn take_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, SimpleSpan, C> {
  if peek_keyword(inp)? == Some(keyword) {
    Ok(inp.take())
  } else {
    Err(unexpected(inp, Expectation::Keyword(keyword.as_str())))
  }
}

/// Tells that the marks of a list which needs an element are there with none between them: the one
/// that closes it stands where `expected` is wanted, and that is the place and the code that the
/// lossless layer reports too.
#[cold]
#[inline(never)]
fn refuse_empty<'inp, C, D>(
  inp: &mut GraphqlInput<'inp, C>,
  closer: Option<SimpleSpan>,
  expected: Expectation,
) -> PResult<'inp, (), C>
where
  C: GraphqlContext<'inp>,
  D: Pair<'inp, SyntacticToken<C::Slice>>,
{
  // Where a mark is missing that was told, and nothing is left to say.
  let Some(closer) = closer else { return Ok(()) };
  let error = Error::unexpected_token(D::Close::kind(), expected, closer);
  inp.emit(closer, error.into())
}

/// Tells that a document holds nothing: its end stands where `expected` is wanted.
#[cold]
#[inline(never)]
fn refuse_empty_document<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
) -> PResult<'inp, (), C> {
  let end = inp.offset();
  let span = SimpleSpan::new(end, end);
  let error = Error::maybe_unexpected_token(None, expected, span);
  inp.emit(span, error.into())
}

/// Gives an AST type its `graphql` door, and with `try` its `try_graphql` door too.
macro_rules! graphql_api {
  ($($(#[$meta:meta])* $slice:ident, $node:ty, $parser:path $(, try $try_parser:path)?;)+) => {$(
    impl<$slice> $node {
      $(#[$meta])*
      ///
      /// The context's source gives the slice that the node holds.
      #[inline]
      pub fn graphql<'inp, C>(
        inp: &mut GraphqlInput<'inp, C>,
      ) -> PResult<'inp, Self, C>
      where
        C: GraphqlContext<'inp, Slice = $slice>,
        $slice: ::tokora::Slice<'inp> + Clone,
      {
        $parser(inp)
      }

      $(
        /// Attempts what [`graphql`](Self::graphql) parses, and declines without consuming where it
        /// does not begin.
        ///
        /// The context's source gives the slice that the node holds.
        #[inline]
        pub fn try_graphql<'inp, C>(
          inp: &mut GraphqlInput<'inp, C>,
        ) -> PResult<'inp, $crate::tk::ParseAttempt<Self>, C>
        where
          C: GraphqlContext<'inp, Slice = $slice>,
          $slice: ::tokora::Slice<'inp> + Clone,
        {
          $try_parser(inp)
        }
      )?
    }
  )+};
}
use graphql_api;

/// Parses one committed GraphQL name.
///
/// It takes one token, whatever that is.
fn name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ast::Name<C::Slice>, C> {
  match eat_name(inp)? {
    Some(name) => Ok(name),
    None => {
      let refused = unexpected_or_end(inp, Expectation::Unspecified);
      Err(take_refused(inp, refused))
    }
  }
}

fn try_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ast::Name<C::Slice>>, C> {
  eat_name(inp).map(ParseAttempt::from)
}

/// Parses a GraphQL fragment name (`Name` but not `on`).
///
/// This is deliberately a dialect production instead of a generic atom: the
/// exclusion is a GraphQL grammar rule, and the rejection remains non-consuming
/// so a surrounding production can retain the token for recovery or dispatch.
pub fn fragment_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ast::FragmentName<C::Slice>, C> {
  match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier && head.text().as_ref() != b"on" => {
      let span = inp.take();
      Ok(ast::FragmentName::new(span, inp.text(&span)))
    }
    _ => Err(unexpected(inp, Expectation::FragmentName)),
  }
}

graphql_api! {
  /// Parses one committed GraphQL name.
  ///
  /// See the [GraphQL Names specification](https://spec.graphql.org/draft/#sec-Names).
  S, ast::Name<S>, name, try try_name;

  /// Parses one committed GraphQL fragment name.
  ///
  /// `on` is rejected without being consumed.
  ///
  /// See the [GraphQL Fragments specification](https://spec.graphql.org/draft/#sec-Language.Fragments).
  S, ast::FragmentName<S>, fragment_name;
}

#[cfg(test)]
mod tests;
