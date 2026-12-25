//! GraphQLx executable and constant argument productions.
//!
//! Singular arguments commit to `Name ':' Value` and report diagnostics at the
//! malformed phase. Absent collections leave input untouched and yield an
//! empty zero-width list; after `(` they commit through the matching `)`.
//! GraphQLx retains GraphQL's argument structure while admitting GraphQLx input
//! values in the value position.
//!
//! See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).

use smear_lexer::{graphqlx::syntactic::SyntacticTokenKind as Kind, tk::PResult};
use tokora::{SimpleSpan, punct::Paren};

use super::{
  GraphqlxContext, GraphqlxInput, graphqlx_api, take, take_name,
  value::{const_value, refuse_expression_after, schema_value, value},
};
use crate::{
  combinator::{Enclosed, enclosed, list},
  graphqlx::{
    ast::{Argument, Arguments, ConstArgument, ConstArguments},
    error::Expectation,
  },
};

/// Parses one committed executable GraphQLx `Argument` production.
///
/// The `Name ':' Value` structure follows GraphQL, while `Value` admits the
/// GraphQLx input-value extensions.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn argument<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Argument<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let value = value(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(Argument::new(span, name, value))
}

/// Parses one committed constant GraphQLx `Argument` production.
///
/// This follows GraphQL's constant-argument form, rejecting variables while
/// admitting GraphQLx constant input-value extensions.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn const_argument<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArgument<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_argument_body::<C, false>(inp)
}

/// Parses one committed GraphQLx `Argument` production in a schema position: an argument of a
/// directive that a type-system definition or extension applies.
///
/// Every argument [`const_argument`] reads is one here, and its value is a schema value: a typed
/// object or a typed value is one too.
pub fn schema_argument<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArgument<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_argument_body::<C, true>(inp)
}

/// The constant argument both constant grammars read, its value read by an executable document's
/// constant grammar, or by a schema position's when `SCHEMA` holds.
#[inline]
fn const_argument_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArgument<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let value = if SCHEMA {
    schema_value(inp)?
  } else {
    const_value(inp)?
  };
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ConstArgument::new(span, name, value))
}

/// The `(`-committed half of [`arguments`], for a caller that has seen the `(`.
#[inline]
pub(super) fn committed_arguments<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Arguments<C::Slice, SimpleSpan, C::Alloc>, C> {
  let Enclosed { span, elements, .. } = enclosed::<C, Paren, _>(inp, |inp, _, arguments| {
    arguments.push(argument(inp)?);
    Ok(true)
  })?;
  Ok(Arguments::new(span, elements))
}

/// The `(`-committed half of [`const_arguments`], and of [`schema_arguments`] when `SCHEMA` holds,
/// for a caller that has seen the `(`. In a schema position what goes on with an expression where an
/// argument may begin is refused there, against the block it offers.
pub(super) fn committed_const_arguments<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Paren, _>(inp, |inp, _, arguments| {
    if SCHEMA {
      refuse_expression_after(inp)?;
    }
    arguments.push(const_argument_body::<C, SCHEMA>(inp)?);
    Ok(true)
  })?;
  Ok(ConstArguments::new(span, elements))
}

/// Parses an executable GraphQLx `Arguments` collection.
///
/// When `(` is absent, this returns an empty zero-width collection without
/// consuming input. Once the opener is present, malformed members and a
/// missing `)` are committed errors.
///
/// The collection shape follows GraphQL; its members admit GraphQLx input
/// values.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn arguments<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Arguments<C::Slice, SimpleSpan, C::Alloc>, C> {
  if inp.at(Kind::LParen)? {
    return committed_arguments(inp);
  }
  Ok(Arguments::new(inp.since(inp.offset()), list(inp)))
}

/// Parses a constant GraphQLx `Arguments` collection.
///
/// When `(` is absent, this returns an empty zero-width collection without
/// consuming input. Once the opener is present, malformed members and a
/// missing `)` are committed errors, and variables are rejected in values.
///
/// The collection shape follows GraphQL; its members admit GraphQLx constant
/// input-value extensions.
///
/// See the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
pub fn const_arguments<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_arguments_body::<C, false>(inp)
}

/// Parses a GraphQLx `Arguments` collection in a schema position: the arguments of a directive that
/// a type-system definition or extension applies.
///
/// When `(` is absent, this returns an empty zero-width collection without consuming input. Every
/// collection [`const_arguments`] reads is one here, and each argument is a [`schema_argument`].
pub fn schema_arguments<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_arguments_body::<C, true>(inp)
}

#[inline]
fn const_arguments_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstArguments<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  if inp.at(Kind::LParen)? {
    return committed_const_arguments::<C, SCHEMA>(inp);
  }
  Ok(ConstArguments::new(inp.since(inp.offset()), list(inp)))
}

graphqlx_api! {
  /// Parses one committed executable GraphQLx argument.
  ///
  /// GraphQLx preserves GraphQL's argument structure and admits extended input
  /// values.
  ///
  /// See [`argument`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, Argument<S, SimpleSpan, A>, argument;

  /// Parses one committed constant GraphQLx argument.
  ///
  /// GraphQLx preserves GraphQL's constant-argument structure and admits
  /// extended constant input values.
  ///
  /// See [`const_argument`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArgument<S, SimpleSpan, A>, const_argument;

  /// Parses executable GraphQLx arguments, returning an empty zero-width list
  /// without consuming input when `(` is absent.
  ///
  /// Its members admit GraphQLx input-value extensions.
  ///
  /// See [`arguments`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, Arguments<S, SimpleSpan, A>, arguments;

  /// Parses constant GraphQLx arguments, returning an empty zero-width list
  /// without consuming input when `(` is absent.
  ///
  /// Its members admit GraphQLx constant input-value extensions.
  ///
  /// See [`const_arguments`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArguments<S, SimpleSpan, A>, const_arguments;

  /// Parses one committed GraphQLx argument in a schema position.
  ///
  /// See [`schema_argument`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArgument<S, SimpleSpan, A>, schema_argument as graphqlx_schema;

  /// Parses GraphQLx arguments in a schema position, returning an empty zero-width list without
  /// consuming input when `(` is absent.
  ///
  /// See [`schema_arguments`] and the [GraphQL Arguments specification](https://spec.graphql.org/draft/#sec-Language.Arguments).
  S in A, ConstArguments<S, SimpleSpan, A>, schema_arguments as graphqlx_schema;
}

#[cfg(test)]
mod tests;
