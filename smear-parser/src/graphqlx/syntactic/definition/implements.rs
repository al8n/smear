//! GraphQLx `implements` clauses.

use super::*;

/// Parses the interfaces of an `implements` clause whose keyword is `keyword`.
fn implements_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: SimpleSpan,
) -> PResult<'inp, ImplementInterfaces<C::Slice, SimpleSpan, C::Alloc>, C> {
  inp.eat(Kind::Ampersand)?;
  let first = type_path(inp)?;
  let mut interfaces = list_of(inp, first)?;
  while inp.eat(Kind::Ampersand)?.is_some() {
    make_room(inp, &mut interfaces)?;
    interfaces.push(type_path(inp)?);
  }
  Ok(ImplementInterfaces::new(
    inp.since(keyword.start()),
    interfaces,
  ))
}

/// The `implements` clause at the head, or `None` where no `implements` is.
#[inline]
pub(super) fn eat_implements<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ImplementInterfaces<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match eat_keyword(inp, ContextualKeyword::Implements)? {
    Some(keyword) => implements_after_keyword(inp, keyword).map(Some),
    None => Ok(None),
  }
}

/// Parses a GraphQLx `implements` clause with path-capable interfaces.
///
/// Qualified interface paths are a GraphQLx extension.
///
/// See the [GraphQL Implements Interfaces specification](https://spec.graphql.org/draft/#ImplementsInterfaces).
pub fn implements<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ImplementInterfaces<C::Slice, SimpleSpan, C::Alloc>, C> {
  let keyword = take_keyword(inp, ContextualKeyword::Implements)?;
  implements_after_keyword(inp, keyword)
}

/// Attempts a GraphQLx `implements` clause without consuming when absent.
///
/// See the [GraphQL Implements Interfaces specification](https://spec.graphql.org/draft/#ImplementsInterfaces).
pub fn try_implements<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ImplementInterfaces<C::Slice, SimpleSpan, C::Alloc>>, C> {
  eat_implements(inp).map(ParseAttempt::from)
}

graphqlx_api! {
  /// Parses a GraphQLx `implements` clause.
  ///
  /// Qualified interface paths are a GraphQLx extension.
  ///
  /// See the [GraphQL Implements Interfaces specification](https://spec.graphql.org/draft/#ImplementsInterfaces).
  S in A, ImplementInterfaces<S, SimpleSpan, A>, implements;
}
