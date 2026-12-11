//! GraphQLx scalar type definitions.

use super::*;

/// A scalar's tail after its `scalar`, its default read at an item's end, `QUERIES` saying whether
/// a query may begin after it.
pub(super) fn scalar_after_keyword<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<ScalarTypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let name = definition_name(inp)?;
  let implements: Option<ImplementInterfaces<GraphqlxSlice<'inp, Src>>> =
    try_implements(inp)?.into();
  let directives = optional_const_directives(inp)?;
  // The clause ends the definition and forces nothing after it, as a directive definition's does.
  let where_clause = match try_where_clause_before::<Src, Ctx, QUERIES>(inp)? {
    ParseAttempt::Accept(where_clause) => Some(where_clause),
    ParseAttempt::Decline => None,
  };
  let default_value = optional_definition_default::<Src, Ctx, QUERIES>(inp)?;
  Ok(ScalarTypeDefinition::new(
    SimpleSpan::new(start, inp.span().end()),
    name,
    implements,
    directives,
    where_clause,
    default_value,
  ))
}

definition_parser!(
  /// Parses a GraphQLx scalar type definition.
  ///
  /// An `implements` clause after the name, a `where` clause after the directives and a default
  /// at the end are GraphQLx extensions.
  ///
  /// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
  pub scalar_type_definition,
  inp,
  ScalarTypeDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Scalar)?.start();
    scalar_after_keyword::<Src, Ctx, true>(inp, start)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx scalar type definition.
  ///
  /// An `implements` clause after the name, a `where` clause after the directives and a default
  /// at the end are GraphQLx extensions.
  ///
  /// See the [GraphQL Scalar Type Definition specification](https://spec.graphql.org/draft/#ScalarTypeDefinition).
  S,
  ScalarTypeDefinition<S>,
  scalar_type_definition,
  [contextual, expressions]
);
