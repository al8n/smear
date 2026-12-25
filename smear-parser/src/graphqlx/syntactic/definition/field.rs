//! GraphQLx SDL field definitions.

use super::{arguments::eat_arguments_definition, *};

/// Parses one GraphQLx SDL field definition.
///
/// GraphQLx extends the field's type and constant-value positions, and a field may write a
/// default between its type and its directives, read as an input value's is.
///
/// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
pub fn field_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, FieldDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let name = take_name(inp)?;
  let arguments_definition = eat_arguments_definition(inp)?;
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let default_value = optional(inp, Kind::Equal, field_default)?;
  let directives = eat_schema_directives(inp)?;
  let span = inp.since(start);
  Ok(Described::new(
    span,
    description,
    FieldDefinitionCore::new(
      span,
      name,
      arguments_definition,
      ty,
      default_value,
      directives,
    ),
  ))
}

/// Parses a field's default, whose `=` is the head. What goes on with an expression behind it is
/// refused where it stands, against the block it offers, as an input value's is. Out of line, so that
/// a field with no default holds none of this in its frame.
#[inline(never)]
fn field_default<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Box<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>, C> {
  let start = take(inp, Kind::Equal, Expectation::Equal)?.start();
  let value = schema_value(inp)?;
  refuse_expression_after(inp)?;
  let default = DefaultInputValue::new(inp.since(start), value);
  inp.boxed(default)
}

/// Parses a nonempty GraphQLx SDL fields definition.
///
/// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
pub fn fields_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, FieldsDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, definitions) = nonempty::<C, Brace, _>(inp, Expectation::Name, field_definition)?;
  Ok(FieldsDefinition::new(span, definitions))
}

/// Attempts an SDL fields definition without consuming when `{` is absent.
///
/// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
pub fn try_fields_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<FieldsDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  optional(inp, Kind::LBrace, fields_definition).map(ParseAttempt::from)
}

graphqlx_api! {
  /// Parses one GraphQLx SDL field definition.
  ///
  /// GraphQLx extends the field's type and constant-value positions, and a field may write a
  /// default between its type and its directives, read as an input value's is.
  ///
  /// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
  S in A, FieldDefinition<S, SimpleSpan, A>, field_definition;

  /// Parses a nonempty GraphQLx SDL fields definition.
  ///
  /// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
  S in A, FieldsDefinition<S, SimpleSpan, A>, fields_definition;
}
