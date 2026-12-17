//! GraphQLx SDL field definitions.

use super::*;

definition_parser!(
  /// Parses one GraphQLx SDL field definition.
  ///
  /// GraphQLx extends the field's type and constant-value positions, and a field may write a
  /// default between its type and its directives, read as an input value's is.
  ///
  /// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
  pub field_definition,
  inp,
  FieldDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let node_start = inp.cursor_trimmed()?;
    let description = description(inp)?;
    let name = take_name(inp)?;
    let arguments_definition: Option<ArgumentsDefinition<GraphqlxSlice<'inp, Src>>> =
      try_arguments_definition(inp)?.into();
    take_colon(inp)?;
    let ty = take_type(inp)?;
    // One read of the head after the type decides both optional parts. A field writes neither
    // far more often than either, and then no directive list is built only to be dropped.
    let (default_value, directives) = match super::super::peek_kind(inp)? {
      Some(SyntacticTokenKind::Equal) => field_default_then_directives(inp)?,
      Some(SyntacticTokenKind::At) => (None, optional_const_directives(inp)?),
      _ => (None, None),
    };
    let span = inp.span_since_trimmed(&node_start);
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
);

definition_parser!(
  /// A field's default, from its `=`, and the directives after it. What goes on with an expression
  /// after the default is refused where it stands, against the block it offers, as an input
  /// value's is. Out of line, so that a field with no default holds none of this in its frame.
  #[inline(never)]
  field_default_then_directives,
  inp,
  (
    Option<Box<DefaultInputValue<GraphqlxSlice<'inp, Src>>>>,
    Option<ConstDirectives<GraphqlxSlice<'inp, Src>>>,
  ),
  [contextual, expressions],
  {
    let default_value = schema_default_value(inp)?.map(Box::new);
    super::super::value::refuse_expression_after(inp)?;
    let directives = optional_const_directives(inp)?;
    Ok((default_value, directives))
  }
);

definition_parser!(
  /// Parses a nonempty GraphQLx SDL fields definition.
  ///
  /// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
  pub fields_definition,
  inp,
  FieldsDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    // `{}` is refused at its `}`, where the lossless layer reports it (Codex #323 R15).
    refuse_empty_delimited(inp, Delimiters::Braces, Expectation::Name)?;
    field_definition
      .repeated_while::<_, U1>(decide_brace_tail::<Src, Ctx>)
      .at_least(1)
      .delimited_by_braces()
      .collect_with(Vec::new())
      .spanned_trimmed()
      .parse_input(inp)
      .map(|Spanned { span, data }| FieldsDefinition::new(span, data))
  }
);

definition_parser!(
  /// Attempts an SDL fields definition without consuming when `{` is absent.
  ///
  /// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
  pub try_fields_definition,
  inp,
  ParseAttempt<FieldsDefinition<GraphqlxSlice<'inp, Src>>>,
  [contextual, expressions],
  {
    fields_definition
      .peek_then_try::<_, U1>(decide_lbrace_opener::<Src, Ctx>)
      .try_parse_input(inp)
  }
);

impl_definition_api!(
  /// Parses one GraphQLx SDL field definition.
  ///
  /// GraphQLx extends the field's type and constant-value positions, and a field may write a
  /// default between its type and its directives, read as an input value's is.
  ///
  /// See the [GraphQL Field Definition specification](https://spec.graphql.org/draft/#FieldDefinition).
  S,
  FieldDefinition<S>,
  field_definition,
  [contextual, expressions]
);
impl_definition_api!(
  /// Parses a nonempty GraphQLx SDL fields definition.
  ///
  /// See the [GraphQL Fields Definition specification](https://spec.graphql.org/draft/#FieldsDefinition).
  S,
  FieldsDefinition<S>,
  fields_definition,
  [contextual, expressions]
);
