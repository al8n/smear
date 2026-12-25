//! SDL scalar type-definition parsing.

use super::*;

/// Parses the committed tail of a scalar type definition behind its keyword, which begins at
/// `start`.
pub(super) fn scalar_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ScalarTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  Ok(ScalarTypeDefinition::new(
    inp.since(start),
    name,
    directives,
  ))
}

/// Parses a scalar type definition.
///
/// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
pub fn scalar_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ScalarTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Scalar)?.start();
  scalar_after_keyword(inp, start)
}

graphql_api! {
  /// Parses a scalar type definition.
  ///
  /// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
  S in A, ScalarTypeDefinition<S, A>, scalar_type_definition;
}
