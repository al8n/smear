//! SDL implemented-interface parsing.

use super::*;

/// The `implements` clause at the head, or `None` where the keyword is not there.
#[inline]
pub(super) fn eat_implements<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ImplementInterfaces<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>>, C> {
  if peek_keyword(inp)? != Some(ContextualKeyword::Implements) {
    return Ok(None);
  }
  let start = inp.take().start();
  let interfaces = names(inp, Kind::Ampersand)?;
  Ok(Some(ImplementInterfaces::new(inp.since(start), interfaces)))
}

/// Parses an SDL `implements` clause.
///
/// See the [GraphQL Implements Interfaces specification](https://spec.graphql.org/draft/#ImplementsInterfaces).
pub fn implements<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ImplementInterfaces<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>, C> {
  match eat_implements(inp)? {
    Some(implements) => Ok(implements),
    None => Err(unexpected(inp, Expectation::Keyword("implements"))),
  }
}

/// Attempts an SDL `implements` clause, declining when `implements` is absent.
pub fn try_implements<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<
  'inp,
  ParseAttempt<ImplementInterfaces<Name<C::Slice>, Vec<Name<C::Slice>, C::Alloc>>>,
  C,
> {
  eat_implements(inp).map(ParseAttempt::from)
}

graphql_api! {
  /// Parses an SDL `implements` clause.
  ///
  /// See the [GraphQL Implements Interfaces specification](https://spec.graphql.org/draft/#ImplementsInterfaces).
  S in A, ImplementInterfaces<Name<S>, Vec<Name<S>, A>>, implements, try try_implements;
}
