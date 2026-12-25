//! SDL schema definition and root-operation parsing.

use super::*;

/// Parses an SDL root operation type definition.
///
/// See the [GraphQL Root Operation Type Definition specification](https://spec.graphql.org/draft/#RootOperationTypeDefinition).
pub fn root_operation_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, RootOperationTypeDefinition<C::Slice>, C> {
  let start = inp.here()?;
  let operation_type = operation_type(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let name = take_name(inp)?;
  Ok(RootOperationTypeDefinition::new(
    inp.since(start),
    operation_type,
    name,
  ))
}

/// Parses a nonempty SDL root-operation-types definition.
///
/// See the [GraphQL Root Operation Types Definition specification](https://spec.graphql.org/draft/#RootOperationTypesDefinition).
pub fn root_operation_types_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, RootOperationTypesDefinition<C::Slice, C::Alloc>, C> {
  let (span, definitions) = nonempty::<C, Brace, _>(
    inp,
    Expectation::OperationType,
    root_operation_type_definition,
  )?;
  Ok(RootOperationTypesDefinition::new(span, definitions))
}

/// Parses the committed tail of a schema definition behind its keyword, which begins at `start`.
///
/// The `{` is confirmed before the root operations are entered, and its absence is refused as an
/// expected `{` where it belongs: a list entered without its opener can consume a closer that
/// belongs to an enclosing production.
pub(super) fn schema_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, SchemaDefinition<C::Slice, C::Alloc>, C> {
  let directives = eat_const_directives(inp)?;
  if !inp.at(Kind::LBrace)? {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  let operations = root_operation_types_definition(inp)?;
  let span = SimpleSpan::new(start, operations.span().end());
  Ok(SchemaDefinition::new(span, directives, operations))
}

/// Parses a schema definition.
///
/// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
pub fn schema_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, SchemaDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Schema)?.start();
  schema_after_keyword(inp, start)
}

graphql_api! {
  /// Parses an SDL root operation type definition.
  ///
  /// See the [GraphQL Root Operation Type Definition specification](https://spec.graphql.org/draft/#RootOperationTypeDefinition).
  S, RootOperationTypeDefinition<S>, root_operation_type_definition;

  /// Parses a nonempty SDL root-operation-types definition.
  ///
  /// See the [GraphQL Root Operation Types Definition specification](https://spec.graphql.org/draft/#RootOperationTypesDefinition).
  S in A, RootOperationTypesDefinition<S, A>, root_operation_types_definition;

  /// Parses a schema definition.
  ///
  /// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
  S in A, SchemaDefinition<S, A>, schema_definition;
}
