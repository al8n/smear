//! SDL description parsing.

use super::{super::value::eat_string, *};

/// Parses an optional SDL description.
///
/// A non-string head is left available for the following committed production.
/// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description).
#[inline]
pub fn description<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<StringValue<C::Slice>>, C> {
  eat_string(inp)
}
