//! GraphQLx named type-definition dispatch.

use super::*;

/// Enters a named type-definition tail after the leading keyword was consumed
/// and classified by fused dispatch. `QUERIES` says whether a query may begin after the definition,
/// which a default at its end reads.
pub(super) fn type_definition_after_keyword<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  keyword: ContextualKeyword,
  start: usize,
) -> Result<TypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> + DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  match keyword {
    ContextualKeyword::Scalar => {
      super::scalar::scalar_after_keyword::<Src, Ctx, QUERIES>(inp, start)
        .map(TypeDefinition::Scalar)
    }
    ContextualKeyword::Type => super::object::type_after_keyword::<Src, Ctx, QUERIES>(inp, start),
    ContextualKeyword::Interface => {
      super::interface::interface_after_keyword::<Src, Ctx, QUERIES>(inp, start)
        .map(TypeDefinition::Interface)
    }
    ContextualKeyword::Union => {
      super::union::union_after_keyword::<Src, Ctx, QUERIES>(inp, start).map(TypeDefinition::Union)
    }
    ContextualKeyword::Enum => {
      super::enum_type::enum_after_keyword::<Src, Ctx, QUERIES>(inp, start)
        .map(TypeDefinition::Enum)
    }
    ContextualKeyword::Input => {
      super::input_object::input_object_after_keyword::<Src, Ctx, QUERIES>(inp, start)
        .map(TypeDefinition::InputObject)
    }
    _ => expected_definition_phase(inp, Expectation::Production("a type definition")),
  }
}

definition_parser!(
  /// Parses one GraphQLx named type definition with fused one-token dispatch.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses to
  /// the corresponding GraphQL type-definition forms.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  pub type_definition,
  inp,
  TypeDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let identifier_head =
      |Spanned { span, data: token }: Spanned<GraphqlxToken<'inp, Src>, SimpleSpan>,
       inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let kind = token.kind();
        let keyword = keyword_of(&token);
        match token {
          GraphqlxToken::<'inp, Src>::Identifier(_) => match keyword {
            Some(
              keyword @ (ContextualKeyword::Scalar
              | ContextualKeyword::Type
              | ContextualKeyword::Interface
              | ContextualKeyword::Union
              | ContextualKeyword::Enum
              | ContextualKeyword::Input),
            ) => type_definition_after_keyword::<Src, Ctx, true>(inp, keyword, span.start()),
            _ => Err(
              DialectGraphqlxError::unexpected_token(
                kind,
                Expectation::Production("a type definition"),
                span,
              )
              .into(),
            ),
          },
          _ => unreachable!("fused GraphQLx type-definition arm received a non-identifier token"),
        }
      };
    match (identifier_head,)
      .fused_dispatch_on_kind(&[SyntacticTokenKind::Identifier])
      .try_parse_input(inp)?
    {
      ParseAttempt::Accept(definition) => Ok(definition),
      ParseAttempt::Decline => expected_definition_phase(inp, Expectation::Production("a type definition")),
    }
  }
);

definition_parser!(
  /// Parses one GraphQLx named type definition with an optional description.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  pub described_type_definition,
  inp,
  Described<TypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let node_start = inp.cursor_trimmed()?;
    let description = description(inp)?;
    let definition = type_definition(inp)?;
    Ok(Described::new(
      inp.span_since_trimmed(&node_start),
      description,
      definition,
    ))
  }
);

impl_definition_api!(
  /// Parses one GraphQLx named type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses to
  /// the corresponding GraphQL type-definition forms.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S,
  TypeDefinition<S>,
  type_definition,
  [contextual, expressions]
);
impl_definition_api!(
  /// Parses one GraphQLx named type definition with an optional description.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S,
  Described<TypeDefinition<S>, S>,
  described_type_definition,
  [contextual, expressions]
);
