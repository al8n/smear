//! GraphQL executable and constant argument productions.
//!
//! Singular arguments are committed `Name ':' Value` parsers with phase-local
//! diagnostics. Absent argument lists produce an empty, zero-width collection
//! without consuming; after a `(` opener they remain committed through `)`.
//! Associated entry points are exposed directly on the GraphQL AST argument
//! types.

use smear_lexer::{graphql::syntactic::SyntacticTokenKind as Kind, tk::PResult};
use tokora::{SimpleSpan, punct::Paren};

use super::{
  GraphqlContext, GraphqlInput, graphql_api, take, take_name,
  value::{take_const_value, take_value},
};
use crate::{
  combinator::{Enclosed, enclosed, list},
  graphql::{
    ast::{Argument, ArgumentList, Arguments, ConstArgument, ConstArguments},
    error::Expectation,
  },
};

/// Parses one executable GraphQL `Argument` production.
///
/// This parser is committed: it requires a name, `:`, and an executable input
/// value, reporting the phase-specific diagnostic when any part is malformed.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn argument<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Argument<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let value = take_value(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(Argument::new(span, name, value))
}

/// Parses one constant GraphQL `Argument` production.
///
/// This parser is committed and rejects variables in the value position while
/// retaining the same name and colon diagnostics as [`argument`].
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn const_argument<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstArgument<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let value = take_const_value(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ConstArgument::new(span, name, value))
}

/// The `(`-committed half of [`arguments`], for a caller that has seen the `(`.
#[inline(always)]
pub(super) fn committed_arguments<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Arguments<C::Slice, C::Alloc>, C> {
  let Enclosed { span, elements, .. } = enclosed::<C, Paren, _>(inp, |inp, _, arguments| {
    arguments.push(argument(inp)?);
    Ok(true)
  })?;
  Ok(ArgumentList::new(span, elements))
}

/// The `(`-committed half of [`const_arguments`], for a caller that has seen the `(`.
pub(super) fn committed_const_arguments<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, C::Alloc>, C> {
  let Enclosed { span, elements, .. } = enclosed::<C, Paren, _>(inp, |inp, _, arguments| {
    arguments.push(const_argument(inp)?);
    Ok(true)
  })?;
  Ok(ArgumentList::new(span, elements))
}

/// Parses an executable GraphQL `Arguments` collection.
///
/// If the next token is not `(`, this parser consumes nothing and returns an
/// empty collection with a zero-width span. After `(` it is committed through
/// `)`. The lenient empty spelling `()` is accepted with its real delimiter span.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn arguments<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Arguments<C::Slice, C::Alloc>, C> {
  if inp.at(Kind::LParen)? {
    return committed_arguments(inp);
  }
  Ok(ArgumentList::new(inp.since(inp.offset()), list(inp)))
}

/// Parses a constant GraphQL `Arguments` collection.
///
/// If the next token is not `(`, this parser consumes nothing and returns an
/// empty collection with a zero-width span. After `(` it is committed through
/// `)`, and its argument values reject variables. The lenient empty spelling
/// `()` is accepted with its real delimiter span.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn const_arguments<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, C::Alloc>, C> {
  if inp.at(Kind::LParen)? {
    return committed_const_arguments(inp);
  }
  Ok(ArgumentList::new(inp.since(inp.offset()), list(inp)))
}

graphql_api! {
  /// Parses one committed executable GraphQL argument.
  ///
  /// See [`argument`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, Argument<S, A>, argument;

  /// Parses one committed constant GraphQL argument.
  ///
  /// See [`const_argument`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArgument<S, A>, const_argument;

  /// Parses executable GraphQL arguments, returning an empty zero-width collection
  /// without consuming when `(` is absent.
  ///
  /// See [`arguments`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, Arguments<S, A>, arguments;

  /// Parses constant GraphQL arguments, returning an empty zero-width collection
  /// without consuming when `(` is absent.
  ///
  /// See [`const_arguments`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArguments<S, A>, const_arguments;
}

#[cfg(test)]
mod tests;
