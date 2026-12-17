//! GraphQLx SDL input-value definitions.

use super::*;

definition_parser!(
  /// Parses one GraphQLx input value definition.
  ///
  /// GraphQLx accepts its extended type and constant-value forms in the
  /// corresponding GraphQL positions.
  ///
  /// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
  pub input_value_definition,
  inp,
  InputValueDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let node_start = inp.cursor_trimmed()?;
    let description = description(inp)?;
    let name = take_name(inp)?;
    take_colon(inp)?;
    let ty = take_type(inp)?;
    let default_value = schema_default_value(inp)?;
    // After a written default, what goes on with an expression is refused where it stands, against
    // the block it offers: one more read of the staged head, and no lex, and none without a default.
    if default_value.is_some() {
      super::super::value::refuse_expression_after(inp)?;
    }
    let directives = optional_const_directives(inp)?;
    let span = inp.span_since_trimmed(&node_start);
    Ok(Described::new(
      span,
      description,
      InputValueDefinitionCore::new(span, name, ty, default_value, directives),
    ))
  }
);

impl_definition_api!(
  /// Parses one GraphQLx input value definition.
  ///
  /// GraphQLx accepts its extended type and constant-value forms in the
  /// corresponding GraphQL positions.
  ///
  /// See the [GraphQL Input Value Definition specification](https://spec.graphql.org/draft/#InputValueDefinition).
  S,
  InputValueDefinition<S>,
  input_value_definition,
  [contextual, expressions]
);
