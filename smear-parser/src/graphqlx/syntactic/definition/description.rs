//! GraphQLx SDL descriptions.

use super::*;

/// Parses an optional GraphQLx SDL description.
///
/// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description).
#[inline]
pub fn description<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<StringValue<C::Slice>>, C> {
  eat_string(inp)
}
