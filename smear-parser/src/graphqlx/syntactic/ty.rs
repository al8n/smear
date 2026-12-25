//! GraphQLx recursive type-reference productions.
//!
//! GraphQLx extends GraphQL's named/list references with paths and generic
//! type arguments. A trailing `!` is folded into the node it immediately
//! follows.
//!
//! See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).

use std::vec::Vec;

use smear_lexer::{
  graphqlx::syntactic::SyntacticTokenKind as Kind,
  tk::{Failure, PResult, problem::TooFewOf},
};
use tokora::{
  SimpleSpan,
  punct::{Angle, Bracket},
};

use super::{
  GraphqlxContext, GraphqlxInput, graphqlx_api, leading_path_separator, name_at_head, path,
  relative_path, unexpected,
};
use crate::{
  combinator::{Enclosed, enclosed, nest, not_closed},
  graphqlx::{
    ast::{DefinitionTypePath, Path, Type, TypeGenerics},
    error::{Expectation, GraphqlxError as Error},
  },
  ty::ListType,
  value::Nested,
};

/// Does a type begin at a token of `kind`? It does at a path's name or root sigil, and at a list's
/// `[`. A `::` starts no path.
#[inline(always)]
const fn begins_type(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::LBracket
  )
}

/// Parses a nonempty list between `<` and `>`, whose elements `element` reads as those of
/// [`enclosed`].
///
/// One that holds nothing, `<>`, is refused at its `>`, against `expected`, which is what the
/// lossless layer reports there. Every GraphQLx angle list is read here, type arguments at every
/// depth and the three parameter lists.
#[inline(always)]
pub(super) fn angles<'inp, C: GraphqlxContext<'inp>, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
  element: impl FnMut(
    &mut GraphqlxInput<'inp, C>,
    Kind,
    &mut Vec<T, C::Alloc>,
  ) -> PResult<'inp, bool, C>,
) -> PResult<'inp, (SimpleSpan, Vec<T, C::Alloc>), C> {
  let Enclosed {
    span,
    elements,
    closer,
  } = enclosed::<C, Angle, _>(inp, element)?;
  if elements.is_empty() {
    refuse_empty_angles(inp, span, closer, expected)?;
  }
  Ok((span, elements))
}

/// Refuses a list of [`angles`] that holds nothing. Where a mark is missing too, that was told, and
/// so are the elements that are not there.
#[cold]
#[inline(never)]
fn refuse_empty_angles<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  span: SimpleSpan,
  closer: Option<SimpleSpan>,
  expected: Expectation,
) -> PResult<'inp, (), C> {
  match closer {
    Some(closer) => Err(Failure::new(Error::unexpected_token(
      Kind::RAngle,
      expected,
      closer,
    ))),
    None => inp.problem(span, TooFewOf::<C>::of(span, 0, 1)),
  }
}

/// The type arguments at the head, or `None` where no `<` is.
#[inline]
pub(super) fn eat_type_generics<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<TypeGenerics<C::Slice, SimpleSpan, C::Alloc>>, C> {
  if !inp.at(Kind::LAngle)? {
    return Ok(None);
  }
  let (span, params) = type_arguments(inp)?;
  Ok(Some(TypeGenerics::new(span, params)))
}

/// Parses the type arguments whose `<` is the head.
#[inline(never)]
fn type_arguments<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<
  'inp,
  (
    SimpleSpan,
    Vec<Type<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>,
  ),
  C,
> {
  angles(inp, Expectation::Type, |inp, kind, params| {
    if !begins_type(kind) {
      return Ok(false);
    }
    params.push(ty(inp)?);
    Ok(true)
  })
}

/// Parses a committed recursive GraphQLx type reference.
///
/// GraphQLx retains GraphQL's named/list references and trailing `!`, while
/// extending named types to paths with optional type arguments.
///
/// See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
pub fn ty<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Type<C::Slice, SimpleSpan, C::Alloc>, C> {
  let path = match inp.peek()? {
    Some(Kind::Identifier) => {
      let first = name_at_head(inp);
      relative_path(inp, first)?
    }
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => path(inp)?,
    Some(Kind::LBracket) => return list_type(inp),
    Some(Kind::PathSeparator) => return Err(leading_path_separator(inp)),
    _ => return Err(unexpected(inp, Expectation::Type)),
  };
  path_type(inp, path)
}

/// Parses what follows the path of a type: its type arguments and its `!`.
#[inline]
fn path_type<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  path: Path<C::Slice, SimpleSpan, C::Alloc>,
) -> PResult<'inp, Type<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = path.span().start();
  // A path's arguments are the second way a GraphQLx type nests, so the list that closes the
  // cycle is the one `Nested` releases. Every other carrier that holds an argument list holds
  // a flat one.
  let generics = if inp.at(Kind::LAngle)? {
    let (span, params) = type_arguments(inp)?;
    Some(TypeGenerics::new(span, Nested::new(params)))
  } else {
    None
  };
  let required = inp.eat(Kind::Bang)?.is_some();
  let span = SimpleSpan::new(start, inp.offset());
  Ok(Type::Path(DefinitionTypePath::new(
    span, path, generics, required,
  )))
}

/// Parses the list type whose `[` is the head.
#[inline(never)]
fn list_type<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Type<C::Slice, SimpleSpan, C::Alloc>, C> {
  let open = inp.take();
  let element = ty(inp)?;
  if inp.eat(Kind::RBracket)?.is_none() {
    not_closed::<C, Bracket>(inp, open)?;
  }
  let required = inp.eat(Kind::Bang)?.is_some();
  let span = SimpleSpan::new(open.start(), inp.offset());
  let list = ListType::new(span, element, required);
  nest(inp, list).map(Type::List)
}

graphqlx_api! {
  /// Parses one committed GraphQLx type reference.
  ///
  /// The parser follows GraphQL's type-reference structure, extended with
  /// GraphQLx paths and generic type arguments.
  ///
  /// See [`ty`] and the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
  S in A, Type<S, SimpleSpan, A>, ty;
}
