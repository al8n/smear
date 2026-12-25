//! SDL arguments-definition parsing.

use super::*;

/// Parses a nonempty SDL arguments definition.
///
/// See the [GraphQL Arguments Definition specification](https://spec.graphql.org/draft/#ArgumentsDefinition).
pub fn arguments_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ArgumentsDefinition<C::Slice, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Paren, _>(inp, Expectation::Name, input_value_definition)?;
  Ok(ArgumentsDefinition::new(span, definitions))
}

/// The arguments definition at the head, or `None` where no `(` is.
#[inline]
pub(super) fn eat_arguments_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ArgumentsDefinition<C::Slice, C::Alloc>>, C> {
  optional(inp, Kind::LParen, arguments_definition)
}

/// Attempts an SDL arguments definition, declining when `(` is absent.
pub fn try_arguments_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ArgumentsDefinition<C::Slice, C::Alloc>>, C> {
  eat_arguments_definition(inp).map(ParseAttempt::from)
}

graphql_api! {
  /// Parses a nonempty SDL arguments definition.
  ///
  /// See the [GraphQL Arguments Definition specification](https://spec.graphql.org/draft/#ArgumentsDefinition).
  S in A, ArgumentsDefinition<S, A>, arguments_definition, try try_arguments_definition;
}
