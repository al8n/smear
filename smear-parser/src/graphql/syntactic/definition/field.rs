//! SDL field-definition parsing.

use super::{arguments::eat_arguments_definition, *};

/// Parses an SDL field definition.
///
/// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
pub fn field_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, FieldDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let name = take_name(inp)?;
  let arguments_definition = eat_arguments_definition(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let directives = eat_const_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    FieldDefinitionCore::new(span, name, arguments_definition, ty, directives),
  ))
}

/// Parses a nonempty SDL fields definition.
///
/// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
pub fn fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, FieldsDefinition<C::Slice, C::Alloc>, C> {
  let (span, definitions) = nonempty::<C, Brace, _>(inp, Expectation::Name, field_definition)?;
  Ok(FieldsDefinition::new(span, definitions))
}

/// The fields definition at the head, or `None` where no `{` is.
#[inline]
pub(super) fn eat_fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<FieldsDefinition<C::Slice, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, fields_definition)
}

/// Attempts an SDL fields definition, declining when `{` is absent.
pub fn try_fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<FieldsDefinition<C::Slice, C::Alloc>>, C> {
  eat_fields_definition(inp).map(ParseAttempt::from)
}

graphql_api! {
  /// Parses an SDL field definition.
  ///
  /// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
  S in A, FieldDefinition<S, A>, field_definition;

  /// Parses a nonempty SDL fields definition.
  ///
  /// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
  S in A, FieldsDefinition<S, A>, fields_definition, try try_fields_definition;
}
