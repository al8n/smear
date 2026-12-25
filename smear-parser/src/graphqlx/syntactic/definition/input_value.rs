//! GraphQLx SDL input-value definitions.

use super::*;

/// Parses one GraphQLx input value definition.
///
/// GraphQLx accepts its extended type and constant-value forms in the
/// corresponding GraphQL positions.
///
/// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
pub fn input_value_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InputValueDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let name = take_name(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let default_value = schema_default_value(inp)?;
  // After a written default, what goes on with an expression is refused where it stands, against
  // the block it offers.
  if default_value.is_some() {
    refuse_expression_after(inp)?;
  }
  let directives = eat_schema_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    InputValueDefinitionCore::new(span, name, ty, default_value, directives),
  ))
}

graphqlx_api! {
  /// Parses one GraphQLx input value definition.
  ///
  /// GraphQLx accepts its extended type and constant-value forms in the
  /// corresponding GraphQL positions.
  ///
  /// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
  S in A, InputValueDefinition<S, SimpleSpan, A>, input_value_definition;
}
