//! GraphQLx SDL arguments definitions.

use super::*;

/// Parses a nonempty GraphQLx SDL arguments definition.
///
/// See the [GraphQL Arguments Definition specification](https://spec.graphql.org/draft/#ArgumentsDefinition).
pub fn arguments_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ArgumentsDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Paren, _>(inp, Expectation::Name, input_value_definition)?;
  Ok(ArgumentsDefinition::new(span, definitions))
}

/// The arguments definition at the head, or `None` where no `(` is.
#[inline]
pub(super) fn eat_arguments_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ArgumentsDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  optional(inp, Kind::LParen, arguments_definition)
}

/// Attempts an SDL arguments definition without consuming when `(` is absent.
///
/// See the [GraphQL Arguments Definition specification](https://spec.graphql.org/draft/#ArgumentsDefinition).
pub fn try_arguments_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ArgumentsDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  eat_arguments_definition(inp).map(ParseAttempt::from)
}

graphqlx_api! {
  /// Parses a nonempty GraphQLx SDL arguments definition.
  ///
  /// See the [GraphQL Arguments Definition specification](https://spec.graphql.org/draft/#ArgumentsDefinition).
  S in A, ArgumentsDefinition<S, SimpleSpan, A>, arguments_definition;
}
