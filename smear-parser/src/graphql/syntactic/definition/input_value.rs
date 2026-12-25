//! SDL input-value definition parsing.

use super::*;

/// Parses an SDL input value definition.
///
/// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
pub fn input_value_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InputValueDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let default_value = default_value(inp)?;
  let directives = eat_const_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    InputValueDefinitionCore::new(span, name, ty, default_value, directives),
  ))
}

graphql_api! {
  /// Parses an SDL input value definition.
  ///
  /// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
  S in A, InputValueDefinition<S, A>, input_value_definition;
}
