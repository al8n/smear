//! GraphQLx interface type definitions.

use super::{implements::eat_implements, *};

/// An interface's tail behind its `interface`, which is at `start`. It stands at `place`.
pub(super) fn interface_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, InterfaceTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields_definition = constrained_body(inp, place, fields_definition)?;
  let default_value = eat_definition_default(inp, place)?;
  Ok(InterfaceTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    fields_definition,
    default_value,
  ))
}

/// Parses a GraphQLx interface type definition.
///
/// GraphQLx adds generic headers, qualified paths, `where` clauses and a default at the end.
///
/// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
pub fn interface_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InterfaceTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Interface)?.start();
  interface_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx interface type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, `where` clauses and a default at the end.
  ///
  /// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
  S in A, InterfaceTypeDefinition<S, SimpleSpan, A>, interface_type_definition;
}
