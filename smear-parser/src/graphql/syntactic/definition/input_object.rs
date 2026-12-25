//! SDL input-object type-definition parsing.

use super::*;

/// Parses a nonempty SDL input-fields definition.
///
/// See the [GraphQL Input Fields Definition specification](https://spec.graphql.org/draft/#InputFieldsDefinition).
pub fn input_fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InputFieldsDefinition<C::Slice, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Brace, _>(inp, Expectation::Name, input_value_definition)?;
  Ok(InputFieldsDefinition::new(span, definitions))
}

/// The input-fields definition at the head, or `None` where no `{` is.
#[inline]
pub(super) fn eat_input_fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<InputFieldsDefinition<C::Slice, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, input_fields_definition)
}

/// Attempts an SDL input-fields definition, declining when `{` is absent.
pub fn try_input_fields_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<InputFieldsDefinition<C::Slice, C::Alloc>>, C> {
  eat_input_fields_definition(inp).map(ParseAttempt::from)
}

/// Parses the committed tail of an input object type definition behind its keyword, which begins at
/// `start`.
pub(super) fn input_object_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, InputObjectTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields_definition = eat_input_fields_definition(inp)?;
  Ok(InputObjectTypeDefinition::new(
    inp.since(start),
    name,
    directives,
    fields_definition,
  ))
}

/// Parses an input object type definition.
///
/// See the [GraphQL Input Object Type Definition specification](https://spec.graphql.org/draft/#InputObjectTypeDefinition).
pub fn input_object_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InputObjectTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Input)?.start();
  input_object_after_keyword(inp, start)
}

graphql_api! {
  /// Parses a nonempty SDL input-fields definition.
  ///
  /// See the [GraphQL Input Fields Definition specification](https://spec.graphql.org/draft/#InputFieldsDefinition).
  S in A, InputFieldsDefinition<S, A>, input_fields_definition, try try_input_fields_definition;

  /// Parses an input object type definition.
  ///
  /// See the [GraphQL Input Object Type Definition specification](https://spec.graphql.org/draft/#InputObjectTypeDefinition).
  S in A, InputObjectTypeDefinition<S, A>, input_object_type_definition;
}
