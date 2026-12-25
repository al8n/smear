//! GraphQLx type aliases, `type Name TypeParams? = Type WhereClause?`.

use super::*;

/// An alias's tail behind its name and its parameters, from its `=` on: the type it names and
/// its `where` clause. It spans from `start` to the type's or the clause's end.
///
/// Out of line: an object, which nearly every `type` definition is, holds none of this in its frame.
#[inline(never)]
pub(super) fn alias_after_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  name: DefinitionName<C::Slice, SimpleSpan, C::Alloc>,
  place: Place,
) -> PResult<'inp, TypeAliasDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  take(inp, Kind::Equal, Expectation::Equal)?;
  let ty = ty(inp)?;
  let where_clause = eat_where_clause(inp, place)?;
  Ok(TypeAliasDefinition::new(
    inp.since(start),
    name,
    ty,
    where_clause,
  ))
}

/// Parses a GraphQLx type alias, `type Name TypeParams? = Type WhereClause?`.
///
/// Anything but `=` behind the name and its parameters is refused there, against
/// `Expectation::Equal`: an object is read by [`object_type_definition`](super::object_type_definition).
pub fn type_alias_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeAliasDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Type)?.start();
  let name = definition_name(inp)?;
  alias_after_name(inp, start, name, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx type alias, `type Name TypeParams? = Type WhereClause?`.
  S in A, TypeAliasDefinition<S, SimpleSpan, A>, type_alias_definition;
}
