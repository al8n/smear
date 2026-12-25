//! GraphQLx input-object type definitions.

use super::{implements::eat_implements, *};

/// Parses a nonempty GraphQLx input-fields definition.
///
/// See the [GraphQL Input Fields Definition specification](https://spec.graphql.org/draft/#InputFieldsDefinition).
pub fn input_fields_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InputFieldsDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Brace, _>(inp, Expectation::Name, input_value_definition)?;
  Ok(InputFieldsDefinition::new(span, definitions))
}

/// Attempts an input-fields definition without consuming when `{` is absent.
///
/// See the [GraphQL Input Fields Definition specification](https://spec.graphql.org/draft/#InputFieldsDefinition).
pub fn try_input_fields_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<InputFieldsDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, input_fields_definition).map(ParseAttempt::from)
}

/// An input object's tail behind its `input`, which is at `start`. It stands at `place`.
pub(super) fn input_object_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, InputObjectTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = definition_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields_definition = constrained_body(inp, place, input_fields_definition)?;
  refuse_derived_default(inp)?;
  Ok(InputObjectTypeDefinition::new(
    inp.since(start),
    name,
    implements,
    directives,
    fields_definition,
  ))
}

/// Parses a GraphQLx input object type definition.
///
/// GraphQLx adds generic headers, qualified paths, an `implements` clause, and
/// `where` clauses.
///
/// See the [GraphQL Input Object Type Definition specification](https://spec.graphql.org/draft/#InputObjectTypeDefinition).
pub fn input_object_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InputObjectTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Input)?.start();
  input_object_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a nonempty GraphQLx input-fields definition.
  ///
  /// See the [GraphQL Input Fields Definition specification](https://spec.graphql.org/draft/#InputFieldsDefinition).
  S in A, InputFieldsDefinition<S, SimpleSpan, A>, input_fields_definition;

  /// Parses a GraphQLx input object type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, an `implements` clause, and
  /// `where` clauses.
  ///
  /// See the [GraphQL Input Object Type Definition specification](https://spec.graphql.org/draft/#InputObjectTypeDefinition).
  S in A, InputObjectTypeDefinition<S, SimpleSpan, A>, input_object_type_definition;
}
