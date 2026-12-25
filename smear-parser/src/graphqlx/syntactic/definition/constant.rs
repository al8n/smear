//! GraphQLx constants, `Description? const Name : Type = Value`: an item as a module is.

use super::*;

/// A constant's tail behind its `const`, started at `start` and described by `description`, behind the
/// pointer that the items hold it by. It stands at `place`.
///
/// The name, then a `:`, the type, an `=` and the value, each refused where it is missing: a `<`
/// behind the name against `Expectation::ConstantColon`, since a constant takes no type parameter,
/// and a missing `=` against `Expectation::Equal`. What goes on with an expression after the value
/// is refused at its token, against the block it offers. The constant spans from `start` to its
/// value's end, and its value from the `=`.
///
/// Out of line: the frame of the item that calls it holds none of the constant's locals.
#[inline(never)]
pub(in crate::graphqlx::syntactic) fn const_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  description: Option<StringValue<C::Slice>>,
  place: Place,
) -> PResult<'inp, Box<ConstDefinition<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>, C> {
  let name = take_name(inp)?;
  if inp.at(Kind::LAngle)? {
    return Err(unexpected(inp, Expectation::ConstantColon));
  }
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let equal = take(inp, Kind::Equal, Expectation::Equal)?;
  let value = default_after_equal(inp, equal, place)?;
  let constant = ConstDefinition::new(inp.since(start), description, name, ty, value);
  inp.boxed(constant)
}

/// Parses a GraphQLx constant, `Description? const Name : Type = Value`.
///
/// Its value is read at an item's end, where no typed object stands at the top, and a query may
/// begin after it: see [`schema_item_value`](super::super::value::schema_item_value).
pub fn const_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  take_keyword(inp, ContextualKeyword::Const)?;
  const_after_keyword(inp, start, description, Place::Mixed).map(|constant| *constant)
}

graphqlx_api! {
  /// Parses a GraphQLx constant, `Description? const Name : Type = Value`.
  S in A, ConstDefinition<S, SimpleSpan, A>, const_definition;
}
