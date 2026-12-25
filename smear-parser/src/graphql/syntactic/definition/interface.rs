//! SDL interface type-definition parsing.

use super::{field::eat_fields_definition, implements::eat_implements, *};

/// Parses the committed tail of an interface type definition behind its keyword, which begins at
/// `start`.
pub(super) fn interface_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, InterfaceTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields_definition = eat_fields_definition(inp)?;
  Ok(InterfaceTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    fields_definition,
  ))
}

/// Parses an interface type definition.
///
/// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
pub fn interface_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InterfaceTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Interface)?.start();
  interface_after_keyword(inp, start)
}

graphql_api! {
  /// Parses an interface type definition.
  ///
  /// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
  S in A, InterfaceTypeDefinition<S, A>, interface_type_definition;
}
