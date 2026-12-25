//! SDL union type-definition parsing.

use super::*;

/// The union-members clause at the head, or `None` where no `=` is.
#[inline]
pub(super) fn eat_union_members<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<UnionMemberTypes<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>>, C> {
  let Some(equal) = inp.eat(Kind::Equal)? else {
    return Ok(None);
  };
  let members = names(inp, Kind::Pipe)?;
  let span = inp.since(equal.start());
  Ok(Some(UnionMemberTypes::new(span, members)))
}

/// Parses an SDL union-members clause.
///
/// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
pub fn union_members<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, UnionMemberTypes<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>, C> {
  match eat_union_members(inp)? {
    Some(members) => Ok(members),
    None => Err(unexpected(inp, Expectation::Equal)),
  }
}

/// Attempts an SDL union-members clause, declining when `=` is absent.
pub fn try_union_members<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<UnionMemberTypes<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>>, C>
{
  eat_union_members(inp).map(ParseAttempt::from)
}

/// Parses the committed tail of a union type definition behind its keyword, which begins at
/// `start`.
pub(super) fn union_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, UnionTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let member_types = eat_union_members(inp)?;
  Ok(UnionTypeDefinition::new(
    inp.since(start),
    name,
    directives,
    member_types,
  ))
}

/// Parses a union type definition.
///
/// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
pub fn union_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, UnionTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Union)?.start();
  union_after_keyword(inp, start)
}

graphql_api! {
  /// Parses an SDL union-members clause.
  ///
  /// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
  S in A, UnionMemberTypes<Name<S>, Vec<Name<S>, A>>, union_members, try try_union_members;

  /// Parses a union type definition.
  ///
  /// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
  S in A, UnionTypeDefinition<S, A>, union_type_definition;
}
