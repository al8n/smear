//! GraphQLx union type definitions and member paths.

use super::{implements::eat_implements, *};

/// Parses the members of a union behind their `=`, which `equal` is.
fn union_members_after_equal<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  equal: SimpleSpan,
) -> PResult<'inp, UnionMemberTypes<C::Slice, SimpleSpan, C::Alloc>, C> {
  inp.eat(Kind::Pipe)?;
  let first = ty(inp)?;
  let mut members = list_of(inp, first)?;
  while inp.eat(Kind::Pipe)?.is_some() {
    make_room(inp, &mut members)?;
    members.push(ty(inp)?);
  }
  Ok(UnionMemberTypes::new(inp.since(equal.start()), members))
}

/// The union member clause at the head, or `None` where no `=` is.
#[inline]
fn eat_union_members<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<UnionMemberTypes<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match inp.eat(Kind::Equal)? {
    Some(equal) => union_members_after_equal(inp, equal).map(Some),
    None => Ok(None),
  }
}

/// Parses a committed GraphQLx union member clause.
///
/// Each member is a type: a qualified, generic-capable path, a list, make_room, and either written with `!`,
/// a GraphQLx extension.
///
/// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
pub fn union_members<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UnionMemberTypes<C::Slice, SimpleSpan, C::Alloc>, C> {
  let equal = take(inp, Kind::Equal, Expectation::Equal)?;
  union_members_after_equal(inp, equal)
}

/// Attempts a GraphQLx union member clause without consuming when `=` is absent.
///
/// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
pub fn try_union_members<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<UnionMemberTypes<C::Slice, SimpleSpan, C::Alloc>>, C> {
  eat_union_members(inp).map(ParseAttempt::from)
}

/// Parses the optional members of a union at `place`, or of its extension, with the optional `where`
/// clause behind them. A clause no members precede is refused at its keyword, before it is read.
pub(super) fn constrained_members<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<
  'inp,
  Option<
    Constrained<
      UnionMemberTypes<C::Slice, SimpleSpan, C::Alloc>,
      WhereClause<C::Slice, SimpleSpan, C::Alloc>,
    >,
  >,
  C,
> {
  let Some(members) = eat_union_members(inp)? else {
    return if peek_keyword(inp)? == Some(ContextualKeyword::Where) {
      Err(unexpected(inp, Expectation::Equal))
    } else {
      Ok(None)
    };
  };
  let where_clause = eat_where_clause(inp, place)?;
  let span = inp.since(members.span().start());
  Ok(Some(Constrained::new(span, where_clause, members)))
}

/// A union's tail behind its `union`, which is at `start`. It stands at `place`. A union with no
/// members takes no default: an `=` after its directives opens its members.
pub(super) fn union_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, UnionTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let member_types = constrained_members(inp, place)?;
  // The second `=` is the default, the first having opened the members. Without one no `=` is here.
  let default_value = eat_definition_default(inp, place)?;
  Ok(UnionTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    member_types,
    default_value,
  ))
}

/// Parses a GraphQLx union type definition.
///
/// GraphQLx adds generic headers, qualified paths, an `implements` clause, `where` clauses and
/// a default after the members.
///
/// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
pub fn union_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UnionTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Union)?.start();
  union_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx union member clause.
  ///
  /// Qualified member paths are a GraphQLx extension.
  ///
  /// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
  S in A, UnionMemberTypes<S, SimpleSpan, A>, union_members;

  /// Parses a GraphQLx union type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, an `implements` clause, `where` clauses and
  /// a default after the members.
  ///
  /// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
  S in A, UnionTypeDefinition<S, SimpleSpan, A>, union_type_definition;
}
