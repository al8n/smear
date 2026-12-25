//! SDL object type-definition parsing.

use super::{field::eat_fields_definition, implements::eat_implements, *};

/// Parses the committed tail of an object type definition behind its keyword, which begins at
/// `start`.
pub(super) fn object_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ObjectTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields_definition = eat_fields_definition(inp)?;
  Ok(ObjectTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    fields_definition,
  ))
}

/// Parses an object type definition.
///
/// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
pub fn object_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ObjectTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Type)?.start();
  object_after_keyword(inp, start)
}

graphql_api! {
  /// Parses an object type definition.
  ///
  /// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
  S in A, ObjectTypeDefinition<S, A>, object_type_definition;
}
