//! GraphQLx object type definitions.

use super::{alias::alias_after_name, implements::eat_implements, *};

/// A `type` definition's tail behind its name and its parameters: an alias where an `=` follows
/// them, and an object everywhere else.
pub(super) fn type_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, TypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  if inp.at(Kind::Equal)? {
    let alias = alias_after_name(inp, start, name, place)?;
    return inp.boxed(alias).map(TypeDefinition::Alias);
  }
  object_after_name(inp, start, name, place).map(TypeDefinition::Object)
}

/// An object's tail behind its name: its `implements` clause, its directives, its `where` clause
/// and its fields, and the refusal of a default after them.
fn object_after_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  name: DefinitionName<C::Slice, SimpleSpan, C::Alloc>,
  place: Place,
) -> PResult<'inp, ObjectTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields_definition = constrained_body(inp, place, fields_definition)?;
  refuse_derived_default(inp)?;
  Ok(ObjectTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    fields_definition,
  ))
}

/// Parses a GraphQLx object type definition.
///
/// GraphQLx adds generic headers, qualified paths, and `where` clauses.
///
/// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
pub fn object_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ObjectTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Type)?.start();
  let name = definition_name(inp)?;
  object_after_name(inp, start, name, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx object type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
  S in A, ObjectTypeDefinition<S, SimpleSpan, A>, object_type_definition;
}
