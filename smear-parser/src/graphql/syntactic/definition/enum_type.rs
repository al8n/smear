//! SDL enum type-definition parsing.

use super::*;

/// Parses an SDL enum-value definition.
///
/// `true`, `false`, and `null` are rejected as required by `EnumValue`.
/// See the [GraphQL Enum Value Definition specification](https://spec.graphql.org/draft/#EnumValueDefinition).
pub fn enum_value_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, EnumValueDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let value = match inp.head()? {
    Some(head)
      if head.kind() == Kind::Identifier
        && !matches!(head.text().as_ref(), b"true" | b"false" | b"null") =>
    {
      take_name(inp)?
    }
    _ => return Err(unexpected(inp, Expectation::EnumValue)),
  };
  let directives = eat_const_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    EnumValueDefinitionCore::new(span, value, directives),
  ))
}

/// Parses a nonempty SDL enum-values definition.
///
/// See the [GraphQL Enum Values Definition specification](https://spec.graphql.org/draft/#EnumValuesDefinition).
pub fn enum_values_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, EnumValuesDefinition<C::Slice, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Brace, _>(inp, Expectation::EnumValue, enum_value_definition)?;
  Ok(EnumValuesDefinition::new(span, definitions))
}

/// The enum-values definition at the head, or `None` where no `{` is.
#[inline]
pub(super) fn eat_enum_values_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<EnumValuesDefinition<C::Slice, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, enum_values_definition)
}

/// Attempts an SDL enum-values definition, declining when `{` is absent.
pub fn try_enum_values_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<EnumValuesDefinition<C::Slice, C::Alloc>>, C> {
  eat_enum_values_definition(inp).map(ParseAttempt::from)
}

/// Parses the committed tail of an enum type definition behind its keyword, which begins at
/// `start`.
pub(super) fn enum_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, EnumTypeDefinition<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let enum_values_definition = eat_enum_values_definition(inp)?;
  Ok(EnumTypeDefinition::new(
    inp.since(start),
    name,
    directives,
    enum_values_definition,
  ))
}

/// Parses an enum type definition.
///
/// See the [GraphQL Enum Type Definition specification](https://spec.graphql.org/draft/#EnumTypeDefinition).
pub fn enum_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, EnumTypeDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Enum)?.start();
  enum_after_keyword(inp, start)
}

graphql_api! {
  /// Parses an SDL enum value definition.
  ///
  /// See the [GraphQL Enum Value Definition specification](https://spec.graphql.org/draft/#EnumValueDefinition).
  S in A, EnumValueDefinition<S, A>, enum_value_definition;

  /// Parses a nonempty SDL enum-values definition.
  ///
  /// See the [GraphQL Enum Values Definition specification](https://spec.graphql.org/draft/#EnumValuesDefinition).
  S in A, EnumValuesDefinition<S, A>, enum_values_definition, try try_enum_values_definition;

  /// Parses an enum type definition.
  ///
  /// See the [GraphQL Enum Type Definition specification](https://spec.graphql.org/draft/#EnumTypeDefinition).
  S in A, EnumTypeDefinition<S, A>, enum_type_definition;
}
