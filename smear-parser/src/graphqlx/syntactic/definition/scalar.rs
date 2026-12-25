//! GraphQLx scalar type definitions.

use super::{implements::eat_implements, *};

/// A scalar's tail behind its `scalar`, which is at `start`. It stands at `place`.
pub(super) fn scalar_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, ScalarTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  // The clause ends the definition and forces nothing after it, as a directive definition's does.
  let where_clause = eat_where_clause(inp, place)?;
  let default_value = eat_definition_default(inp, place)?;
  Ok(ScalarTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    where_clause,
    default_value,
  ))
}

/// Parses a GraphQLx scalar type definition.
///
/// An `implements` clause after the name, a `where` clause after the directives and a default
/// at the end are GraphQLx extensions.
///
/// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
pub fn scalar_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ScalarTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Scalar)?.start();
  scalar_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx scalar type definition.
  ///
  /// An `implements` clause after the name, a `where` clause after the directives and a default
  /// at the end are GraphQLx extensions.
  ///
  /// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
  S in A, ScalarTypeDefinition<S, SimpleSpan, A>, scalar_type_definition;
}
