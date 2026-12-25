//! GraphQLx schema definitions and root operation mappings.

use super::*;

/// What an error calls a root operation's keyword.
const OPERATION_TYPE: Expectation =
  Expectation::Production("`query`, `mutation` or `subscription`");

/// Parses the keyword of a root operation. It takes one token, whatever that is.
fn root_operation_type<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, OperationType, C> {
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Query) => Ok(OperationType::Query(inp.take())),
    Some(ContextualKeyword::Mutation) => Ok(OperationType::Mutation(inp.take())),
    Some(ContextualKeyword::Subscription) => Ok(OperationType::Subscription(inp.take())),
    _ => Err(refuse_leaf(inp, OPERATION_TYPE)),
  }
}

/// Parses one GraphQLx root operation type definition.
///
/// GraphQLx permits a qualified type path after the colon.
///
/// See the [GraphQL Root Operation Type Definition specification](https://spec.graphql.org/draft/#RootOperationTypeDefinition).
pub fn root_operation_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, RootOperationTypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let operation_type = root_operation_type(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let name = type_path(inp)?;
  let span = inp.since(operation_type.span().start());
  Ok(RootOperationTypeDefinition::new(span, operation_type, name))
}

/// Parses a nonempty GraphQLx root-operation-types definition.
///
/// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
pub fn root_operation_types_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, RootOperationTypesDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, definitions) =
    nonempty::<C, Brace, _>(inp, OPERATION_TYPE, root_operation_type_definition)?;
  Ok(RootOperationTypesDefinition::new(span, definitions))
}

/// A schema's tail behind its `schema`, which is at `start`.
///
/// The `{` is confirmed before the root operations are entered, and its absence is refused as an
/// expected `{` where it belongs: a list entered without its opener can consume a closer that
/// belongs to an enclosing production, such as the `}` of a module this definition sits in.
pub(super) fn schema_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, SchemaDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let directives = eat_schema_directives(inp)?;
  if !inp.at(Kind::LBrace)? {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  let operations = root_operation_types_definition(inp)?;
  let span = SimpleSpan::new(start, operations.span().end());
  Ok(SchemaDefinition::new(span, directives, operations))
}

/// Parses a GraphQLx schema definition.
///
/// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
pub fn schema_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, SchemaDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Schema)?.start();
  schema_after_keyword(inp, start)
}

graphqlx_api! {
  /// Parses one GraphQLx root operation type definition.
  ///
  /// GraphQLx permits a qualified type path after the colon.
  ///
  /// See the [GraphQL Root Operation Type Definition specification](https://spec.graphql.org/draft/#RootOperationTypeDefinition).
  S in A, RootOperationTypeDefinition<S, SimpleSpan, A>, root_operation_type_definition;

  /// Parses a nonempty GraphQLx root-operation-types definition.
  ///
  /// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
  S in A, RootOperationTypesDefinition<S, SimpleSpan, A>, root_operation_types_definition;

  /// Parses a GraphQLx schema definition.
  ///
  /// See the [GraphQL Schema Definition specification](https://spec.graphql.org/draft/#SchemaDefinition).
  S in A, SchemaDefinition<S, SimpleSpan, A>, schema_definition;
}
