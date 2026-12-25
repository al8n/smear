//! GraphQLx enum type definitions.

use super::{implements::eat_implements, *};

/// Parses the name of an enum value, which `true`, `false` and `null` are not. It takes one token,
/// whatever that is.
#[inline]
fn enum_value_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Name<C::Slice>, C> {
  let is_name = inp.head()?.is_some_and(|head| {
    head.kind() == Kind::Identifier && !matches!(head.text().as_ref(), b"true" | b"false" | b"null")
  });
  if is_name {
    Ok(name_at_head(inp))
  } else {
    Err(refuse_leaf(inp, Expectation::EnumValue))
  }
}

/// Parses one GraphQLx SDL enum-value definition.
///
/// See the [GraphQL Enum Value Definition specification](https://spec.graphql.org/draft/#EnumValueDefinition).
pub fn enum_value_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, EnumValueDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let value = enum_value_name(inp)?;
  let directives = eat_schema_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    EnumValueDefinitionCore::new(span, value, directives),
  ))
}

/// Parses a nonempty GraphQLx SDL enum-values definition.
///
/// See the [GraphQL Enum Values Definition specification](https://spec.graphql.org/draft/#EnumValuesDefinition).
pub fn enum_values_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, EnumValuesDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Brace, _>(inp, Expectation::EnumValue, enum_value_definition)?;
  Ok(EnumValuesDefinition::new(span, definitions))
}

/// The enum-values definition at the head, or `None` where no `{` is.
#[inline]
pub(super) fn eat_enum_values_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<EnumValuesDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, enum_values_definition)
}

/// Attempts an enum-values definition without consuming when `{` is absent.
///
/// See the [GraphQL Enum Values Definition specification](https://spec.graphql.org/draft/#EnumValuesDefinition).
pub fn try_enum_values_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<EnumValuesDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  eat_enum_values_definition(inp).map(ParseAttempt::from)
}

/// An enum's tail behind its `enum`, which is at `start`. It stands at `place`.
pub(super) fn enum_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, EnumTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let enum_values_definition = eat_enum_values_definition(inp)?;
  let default_value = eat_definition_default(inp, place)?;
  Ok(EnumTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    enum_values_definition,
    default_value,
  ))
}

/// Parses a GraphQLx enum type definition.
///
/// GraphQLx adds generic headers, qualified paths, an `implements` clause and a default at the
/// end.
///
/// See the [GraphQL Enum Type Definition specification](https://spec.graphql.org/draft/#EnumTypeDefinition).
pub fn enum_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, EnumTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Enum)?.start();
  enum_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses one GraphQLx SDL enum-value definition.
  ///
  /// See the [GraphQL Enum Value Definition specification](https://spec.graphql.org/draft/#EnumValueDefinition).
  S in A, EnumValueDefinition<S, SimpleSpan, A>, enum_value_definition;

  /// Parses a nonempty GraphQLx SDL enum-values definition.
  ///
  /// See the [GraphQL Enum Values Definition specification](https://spec.graphql.org/draft/#EnumValuesDefinition).
  S in A, EnumValuesDefinition<S, SimpleSpan, A>, enum_values_definition;

  /// Parses a GraphQLx enum type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, an `implements` clause and a default at the
  /// end.
  ///
  /// See the [GraphQL Enum Type Definition specification](https://spec.graphql.org/draft/#EnumTypeDefinition).
  S in A, EnumTypeDefinition<S, SimpleSpan, A>, enum_type_definition;
}
