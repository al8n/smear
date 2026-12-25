//! GraphQLx executable and constant directive productions.
//!
//! Directives commit after `@`; their names are generic-capable GraphQLx type
//! paths. Absent directive runs leave input untouched and return a zero-width
//! empty collection. Empty argument lists are represented as `None` on the
//! containing directive while still contributing to its span.
//! GraphQLx extends the directive name from GraphQL's name to a generic-capable
//! type path and admits GraphQLx input values in arguments.
//!
//! See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).

use smear_lexer::{graphqlx::syntactic::SyntacticTokenKind as Kind, tk::PResult};
use tokora::SimpleSpan;

use super::{
  GraphqlxContext, GraphqlxInput,
  argument::{committed_arguments, committed_const_arguments},
  generic::type_path,
  graphqlx_api, take,
};
use crate::{
  combinator::{list, list_of, make_room},
  graphqlx::{
    ast::{ConstDirective, ConstDirectives, Directive, Directives},
    error::Expectation,
  },
};

/// Parses a directive after its `@`, which `at` is.
fn directive_after_at<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, Directive<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = type_path(inp)?;
  // The lenient `()` belongs to the directive's span and is stored as no arguments.
  let arguments = if inp.at(Kind::LParen)? {
    Some(committed_arguments(inp)?).filter(|all| !all.arguments().is_empty())
  } else {
    None
  };
  Ok(Directive::new(inp.since(at.start()), name, arguments))
}

/// Parses a constant directive after its `@`, which `at` is. Its arguments are read by an executable
/// document's constant grammar, or by a schema position's when `SCHEMA` holds.
fn const_directive_after_at<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, ConstDirective<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let name = type_path(inp)?;
  let arguments = if inp.at(Kind::LParen)? {
    Some(committed_const_arguments::<C, SCHEMA>(inp)?).filter(|all| !all.arguments().is_empty())
  } else {
    None
  };
  Ok(ConstDirective::new(inp.since(at.start()), name, arguments))
}

/// The directives at the head, or `None` where none is.
#[inline]
pub(super) fn eat_directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<Directives<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match inp.eat(Kind::At)? {
    Some(at) => directives_after_at(inp, at).map(Some),
    None => Ok(None),
  }
}

/// As [`eat_directives`], for the constant ones of an executable document.
#[inline]
pub(super) fn eat_const_directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ConstDirectives<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match inp.eat(Kind::At)? {
    Some(at) => const_directives_after_at::<C, false>(inp, at).map(Some),
    None => Ok(None),
  }
}

/// As [`eat_directives`], for the ones in a schema position, which a type-system definition or
/// extension applies.
#[inline]
pub(super) fn eat_schema_directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ConstDirectives<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match inp.eat(Kind::At)? {
    Some(at) => const_directives_after_at::<C, true>(inp, at).map(Some),
    None => Ok(None),
  }
}

/// Parses a run of directives after its first `@`, which `at` is.
#[inline(never)]
pub(super) fn directives_after_at<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, Directives<C::Slice, SimpleSpan, C::Alloc>, C> {
  let first = directive_after_at(inp, at)?;
  let mut directives = list_of(inp, first)?;
  while let Some(at) = inp.eat(Kind::At)? {
    make_room(inp, &mut directives)?;
    directives.push(directive_after_at(inp, at)?);
  }
  Ok(Directives::new(inp.since(at.start()), directives))
}

/// Parses a run of constant directives after its first `@`, which `at` is, each read as
/// `const_directive_after_at` reads it under the same `SCHEMA`.
#[inline(never)]
fn const_directives_after_at<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, ConstDirectives<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let first = const_directive_after_at::<C, SCHEMA>(inp, at)?;
  let mut directives = list_of(inp, first)?;
  while let Some(at) = inp.eat(Kind::At)? {
    make_room(inp, &mut directives)?;
    directives.push(const_directive_after_at::<C, SCHEMA>(inp, at)?);
  }
  Ok(ConstDirectives::new(inp.since(at.start()), directives))
}

/// Parses one committed executable GraphQLx `Directive` production.
///
/// Its `@` and optional-argument structure follows GraphQL. GraphQLx extends
/// the directive name to a generic-capable type path and permits GraphQLx
/// input values in arguments.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn directive<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Directive<C::Slice, SimpleSpan, C::Alloc>, C> {
  let at = take(inp, Kind::At, Expectation::At)?;
  directive_after_at(inp, at)
}

/// Parses one committed constant GraphQLx `Directive` production.
///
/// This has the GraphQL directive shape, with GraphQLx type paths for names
/// and GraphQLx constant input values in arguments.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn const_directive<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstDirective<C::Slice, SimpleSpan, C::Alloc>, C> {
  let at = take(inp, Kind::At, Expectation::At)?;
  const_directive_after_at::<C, false>(inp, at)
}

/// Parses one committed GraphQLx `Directive` production in a schema position: a directive that a
/// type-system definition or extension applies.
///
/// Every directive [`const_directive`] reads is one here, and its arguments are
/// [`schema_arguments`](super::argument::schema_arguments).
pub fn schema_directive<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstDirective<C::Slice, SimpleSpan, C::Alloc>, C> {
  let at = take(inp, Kind::At, Expectation::At)?;
  const_directive_after_at::<C, true>(inp, at)
}

/// Parses an executable GraphQLx `Directives` collection.
///
/// If `@` is absent, this returns an empty zero-width collection without
/// consuming input. Once a directive head begins, every following `@` is
/// committed to a complete directive.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Directives<C::Slice, SimpleSpan, C::Alloc>, C> {
  Ok(match eat_directives(inp)? {
    Some(directives) => directives,
    None => Directives::new(inp.since(inp.offset()), list(inp)),
  })
}

/// Parses a constant GraphQLx `Directives` collection.
///
/// If `@` is absent, this returns an empty zero-width collection without
/// consuming input. Once a directive head begins, every following `@` is
/// committed to a complete directive and variables are rejected in arguments.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn const_directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstDirectives<C::Slice, SimpleSpan, C::Alloc>, C> {
  Ok(match eat_const_directives(inp)? {
    Some(directives) => directives,
    None => ConstDirectives::new(inp.since(inp.offset()), list(inp)),
  })
}

/// Parses a GraphQLx `Directives` collection in a schema position: the directives a type-system
/// definition or extension applies.
///
/// If `@` is absent, this returns an empty zero-width collection without consuming input. Every
/// collection [`const_directives`] reads is one here, and each directive is a
/// [`schema_directive`].
pub fn schema_directives<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstDirectives<C::Slice, SimpleSpan, C::Alloc>, C> {
  Ok(match eat_schema_directives(inp)? {
    Some(directives) => directives,
    None => ConstDirectives::new(inp.since(inp.offset()), list(inp)),
  })
}

graphqlx_api! {
  /// Parses one committed executable GraphQLx directive.
  ///
  /// GraphQLx extends directive names to generic-capable type paths and admits
  /// extended input values in arguments.
  ///
  /// See [`directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, Directive<S, SimpleSpan, A>, directive;

  /// Parses one committed constant GraphQLx directive.
  ///
  /// GraphQLx extends directive names to generic-capable type paths and admits
  /// extended constant input values in arguments.
  ///
  /// See [`const_directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirective<S, SimpleSpan, A>, const_directive;

  /// Parses executable GraphQLx directives, returning an empty zero-width list
  /// without consuming input when `@` is absent.
  ///
  /// Each directive uses GraphQLx's generic-capable type-path name.
  ///
  /// See [`directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, Directives<S, SimpleSpan, A>, directives;

  /// Parses constant GraphQLx directives, returning an empty zero-width list
  /// without consuming input when `@` is absent.
  ///
  /// Each directive uses GraphQLx's generic-capable type-path name.
  ///
  /// See [`const_directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirectives<S, SimpleSpan, A>, const_directives;

  /// Parses one committed GraphQLx directive in a schema position.
  ///
  /// See [`schema_directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirective<S, SimpleSpan, A>, schema_directive as graphqlx_schema;

  /// Parses GraphQLx directives in a schema position, returning an empty zero-width list without
  /// consuming input when `@` is absent.
  ///
  /// See [`schema_directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirectives<S, SimpleSpan, A>, schema_directives as graphqlx_schema;
}

#[cfg(test)]
mod tests;
